//! The obligation rounds of [`StarkVerify`](super::stark_verify::StarkVerify):
//! how the recursive verifier decides the evaluation obligations of a claim,
//! as `triton_vm::stark::ObligationCheck` does.
//!
//! The snippet has four entry points, which share static memory:
//!
//! - [`ObligationRounds::store_claim_label`] remembers the claim;
//! - the entrypoint runs the obligation rounds, right before the low-degree
//!   test;
//! - [`ObligationRounds::openings_label`] reads and authenticates the openings
//!   of the committed words, right after those of the quotient segments;
//! - [`ObligationRounds::term_label`] adds `Σ_b ξ^(b+1)·h_b(x)` to the DEEP
//!   value at the point `x` of the current query of the main loop.
//!
//! Each committed word is a *column*: the codeword of a direct obligation, or
//! the folded word `g` of a fold round. At a point `x` of `D` with opened value
//! `u`, column `c` contributes
//!
//! ```text
//! κ_c · G(ψ_c·x, e_c) · Σ_i w_i·(u - v_i)/(x - x_i)
//! ```
//!
//! with `(x_i, v_i)` its evaluations, `w_i = 1/∏_{l≠i}(x_i - x_l)` their
//! barycentric weights, and `G(t, e) = Σ_{n<e} t^n` the factor of the degree
//! correction. The sum is `(u - Ans(x))/Z(x)`, the quotient of the Rust
//! verifier, in barycentric form.

use triton_vm::obligation::MAX_LOG2_DOMAIN_LENGTH;
use triton_vm::prelude::*;
use triton_vm::proof_item::ProofItemVariant;
use twenty_first::math::traits::PrimitiveRootOfUnity;
use twenty_first::math::x_field_element::EXTENSION_DEGREE;

use crate::arithmetic::xfe::mod_pow_u32::XfeModPowU32;
use crate::hashing::algebraic_hasher::sample_indices::SampleIndices;
use crate::hashing::algebraic_hasher::sample_scalars::SampleScalars;
use crate::library::StaticAllocation;
use crate::memory::dyn_malloc::DynMalloc;
use crate::prelude::*;
use crate::verifier::stir;
use crate::verifier::vm_proof_iter::dequeue_next_as::DequeueNextAs;

/// The fields of a column, by offset.
mod col {
    pub const KAPPA: usize = 0;
    pub const PSI: usize = 3;
    pub const EXP: usize = 6;
    pub const M: usize = 7;
    pub const PAIRS: usize = 8;
    pub const WEIGHTS: usize = 9;
    pub const ROOT: usize = 10;
    pub const OPENED: usize = 15;
    pub const SIZE: usize = 16;
}

/// The fields of the plan entry of an obligation, by offset.
mod plan {
    pub const KIND: usize = 0;
    pub const POINTER: usize = 1;
    pub const SIZE: usize = 16;
}

/// Where the plan and the bump allocator start in the page of the snippet.
const PLAN_OFFSET: u64 = 1 << 22;
const BUMP_OFFSET: u64 = 1 << 23;

/// The width of the table of the numbers of out-of-domain points.
const TABLE_WIDTH: usize = 33;

/// The table entry of an unsupported parameter.
const UNSUPPORTED: u64 = u32::MAX as u64;

#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub struct ObligationRounds {
    pub stark: Stark,

    /// The address of the word that is 1 if the claim has obligations, and 0
    /// otherwise. [`StarkVerify`](super::stark_verify::StarkVerify) reads it in
    /// its main loop, before it calls [`Self::term_label`].
    pub flag: BFieldElement,
}

impl ObligationRounds {
    pub const MALFORMED_OBLIGATION: i128 = 710;
    pub const UNSUPPORTED_OBLIGATION: i128 = 711;
    pub const WRONG_NUMBER_OF_VALUES: i128 = 712;
    pub const WRONG_ROOT: i128 = 713;

    pub fn store_claim_label(&self) -> String {
        format!("{}_store_claim", self.entrypoint())
    }

    pub fn openings_label(&self) -> String {
        format!("{}_openings", self.entrypoint())
    }

    pub fn term_label(&self) -> String {
        format!("{}_term_all", self.entrypoint())
    }

    fn num_queries_table(&self) -> Vec<BFieldElement> {
        (0..TABLE_WIDTH)
            .map(|e| self.stark.obligation_num_queries(e))
            .map(|n| bfe!(n.map_or(UNSUPPORTED, |n| n as u64)))
            .collect()
    }

    fn num_ood_points_table(&self) -> Vec<BFieldElement> {
        (0..TABLE_WIDTH as u32)
            .flat_map(|d| (0..TABLE_WIDTH).map(move |e| (d, e)))
            .map(|(d, e)| self.stark.obligation_num_ood_points(d, e))
            .map(|n| bfe!(n.map_or(UNSUPPORTED, |n| n as u64)))
            .collect()
    }
}

fn write_table(table: &[BFieldElement], at: &StaticAllocation) -> Vec<LabelledInstruction> {
    table
        .chunks(5)
        .enumerate()
        .flat_map(|(i, chunk)| {
            let pushes = chunk
                .iter()
                .rev()
                .flat_map(|w| triton_asm!(push { w }))
                .collect::<Vec<_>>();
            let address = at.write_address() + bfe!(5 * i as u64);
            triton_asm!({&pushes} push {address} write_mem {chunk.len()} pop 1)
        })
        .collect()
}

impl BasicSnippet for ObligationRounds {
    fn parameters(&self) -> Vec<(DataType, String)> {
        vec![
            (DataType::VoidPointer, "*proof_iter".to_owned()),
            (DataType::VoidPointer, "*ldt_parameters".to_owned()),
        ]
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        vec![]
    }

    fn entrypoint(&self) -> String {
        "tasmlib_verifier_obligation_rounds".to_owned()
    }

    fn code(&self, library: &mut Library) -> Vec<LabelledInstruction> {
        let entrypoint = self.entrypoint();
        let label = |name: &str| format!("{entrypoint}_{name}");

        let dyn_malloc = library.import(Box::new(DynMalloc));
        let sample_scalars = library.import(Box::new(SampleScalars));
        let sample_indices = library.import(Box::new(SampleIndices));
        let xfe_pow = library.import(Box::new(XfeModPowU32));
        let next_as = |library: &mut Library, proof_item| {
            library.import(Box::new(DequeueNextAs { proof_item }))
        };
        let next_as_merkle_root = next_as(library, ProofItemVariant::MerkleRoot);
        let next_as_ood_values = next_as(library, ProofItemVariant::StirOutOfDomainValues);
        let next_as_values = next_as(library, ProofItemVariant::ObligationValues);
        let next_as_auth = next_as(library, ProofItemVariant::AuthenticationStructure);

        let mut var = |n: u32| library.kmalloc(n);
        let v_claim = var(1);
        let v_piter = var(1);
        let v_fri = var(1);
        let v_nobl = var(1);
        let v_page = var(1);
        let v_bump = var(1);
        let v_ncols = var(1);
        let v_ndirect = var(1);
        let v_nfold = var(1);
        let v_dlen = var(1);
        let v_log2d = var(1);
        let v_doff = var(1);
        let v_dy = var(1);
        let v_numq = var(1);
        let v_cursor = var(1);
        let v_frev = var(1);
        let t_queries = var(TABLE_WIDTH as u32);
        let t_ood = var((TABLE_WIDTH * TABLE_WIDTH) as u32);

        // plan
        let v_j = var(1);
        let v_e = var(1);
        let v_entry = var(1);
        let v_p = var(1);
        let v_se = var(1);
        let v_m = var(1);
        let v_d = var(1);
        let v_log = var(1);
        let v_o = var(1);
        let v_q = var(1);
        let v_b = var(1);
        let v_fb = var(1);
        let v_nq = var(1);
        let v_nood = var(1);
        let v_lk = var(1);
        let v_ol = var(1);

        // rounds
        let v_theta = var(3);
        let v_psi = var(3);
        let v_z = var(3);
        let v_wpow = var(3);
        let v_xi = var(3);
        let v_col = var(1);
        let v_groot = var(1);
        let v_oodp = var(1);
        let v_oodv = var(1);
        let v_idx = var(1);
        let v_u = var(1);
        let v_nu = var(1);
        let v_vals = var(1);
        let v_omega = var(1);
        let v_omega8 = var(1);
        let v_n = var(1);
        let v_r = var(1);
        let v_r8 = var(1);
        let v_xi_pt = var(1);
        let v_fsum = var(3);
        let v_gp = var(1);
        let v_s = var(1);
        let v_c = var(1);
        let scratch_col = var(col::SIZE as u32);

        // subroutines
        let v_mroot = var(1);
        let v_tcol = var(1);
        let v_tx = var(1);
        let v_tu = var(3);
        let v_ginv = var(3);
        let v_wpairs = var(1);
        let v_wm = var(1);
        let v_wout = var(1);
        let v_wi = var(1);
        let v_wl = var(1);
        let v_da = var(1);
        let v_db = var(1);
        let v_dv = var(1);
        let v_found = var(1);
        let v_t = var(1);
        let v_ovals = var(1);
        let v_mx = var(1);

        let ld = |a: &StaticAllocation| triton_asm!(push {a.read_address()} read_mem {a.num_words()} pop 1);
        let st = |a: &StaticAllocation| triton_asm!(push {a.write_address()} write_mem {a.num_words()} pop 1);
        // _ *x → _ [x], for an extension-field element at *x
        let read_xfe = triton_asm!(addi {EXTENSION_DEGREE - 1} read_mem {EXTENSION_DEGREE} pop 1);
        // _ [x] *x → _
        let write_xfe = triton_asm!(write_mem {EXTENSION_DEGREE} pop 1);
        // _ → _ *field, of the column at v_col
        let col_field = |field: usize| triton_asm!({&ld(&v_col)} addi {field});
        let neg_xfe = triton_asm!(push -1 xb_mul);

        let ldt_domain_length = stir::param::DOMAIN_LENGTH;
        let ldt_domain_offset = stir::param::DOMAIN_OFFSET;
        let inverse_expansion = bfe!(1_u64 << self.stark.log2_ldt_expansion_factor).inverse();
        let root_of_unity_2_32 = BFieldElement::primitive_root_of_unity(1 << 32).unwrap();
        let folding_factor = 1_usize << self.stark.log2_stir_folding_factor;
        assert_eq!(8, folding_factor, "the fold rounds assume k = 8");

        let malformed = Self::MALFORMED_OBLIGATION;
        let unsupported = Self::UNSUPPORTED_OBLIGATION;
        let wrong_number = Self::WRONG_NUMBER_OF_VALUES;

        let entry_points = triton_asm!(
            // _ *claim → _
            {self.store_claim_label()}:
                {&st(&v_claim)}
                return

            // _ *proof_iter *ldt_parameters → _
            {entrypoint}:
                {&st(&v_fri)}
                {&st(&v_piter)}
                push 0 push {self.flag} write_mem 1 pop 1
                {&ld(&v_claim)} addi 1 read_mem 1 pop 1 {&st(&v_nobl)}
                {&ld(&v_nobl)} push 0 eq skiz return

                call {label("setup")}
                call {label("plan")}
                {&ld(&v_ndirect)} push 0 eq push 0 eq skiz call {label("direct")}
                {&ld(&v_nfold)} push 0 eq push 0 eq skiz call {label("folds")}
                call {label("kappas")}
                push 1 push {self.flag} write_mem 1 pop 1
                return

            // _ *proof_iter *ldt_revealed → _
            {self.openings_label()}:
                {&st(&v_frev)}
                {&st(&v_piter)}
                push {self.flag} read_mem 1 pop 1 push 0 eq skiz return
                {&ld(&v_frev)} read_mem 1 pop 1 {&st(&v_numq)}
                {&ld(&v_numq)} addi -1 {&st(&v_cursor)}
                push 0 {&st(&v_c)}
                call {label("open_loop")}
                return

            // _ (-x) [deep_value] → _ (-x) [deep_value + Σ_b ξ^(b+1)·h_b(x)]
            {self.term_label()}:
                dup 3 push -1 mul {&st(&v_mx)}
                push 0 {&st(&v_c)}
                call {label("term_all_loop")}
                {&ld(&v_cursor)} addi -1 {&st(&v_cursor)}
                return
        );

        let setup = triton_asm!(
            {label("setup")}:
                call {dyn_malloc} {&st(&v_page)}
                {&ld(&v_page)} addi {BUMP_OFFSET} {&st(&v_bump)}
                push 0 {&st(&v_ncols)}
                push 0 {&st(&v_ndirect)}
                push 0 {&st(&v_nfold)}
                {&ld(&v_fri)} addi {ldt_domain_length} read_mem 1 pop 1 {&st(&v_dlen)}
                {&ld(&v_dlen)} log_2_floor {&st(&v_log2d)}
                {&ld(&v_fri)} addi {ldt_domain_offset} read_mem 1 pop 1 {&st(&v_doff)}
                {&ld(&v_dlen)} push {inverse_expansion} mul {&st(&v_dy)}
                {&write_table(&self.num_queries_table(), &t_queries)}
                {&write_table(&self.num_ood_points_table(), &t_ood)}
                return
        );

        // Pass 1: check every obligation and classify it, as `ObligationPlan::new`.
        let plan_code = triton_asm!(
            {label("plan")}:
                {&ld(&v_claim)} addi 2 {&st(&v_e)}
                push 0 {&st(&v_j)}
                call {label("plan_loop")}
                return

            {label("plan_loop")}:
                {&ld(&v_j)} {&ld(&v_nobl)} eq skiz return
                {&ld(&v_page)} addi {PLAN_OFFSET} {&ld(&v_j)} push {plan::SIZE} mul add {&st(&v_entry)}
                {&ld(&v_e)} addi 1 {&st(&v_p)}
                {&ld(&v_e)} read_mem 1 pop 1 addi 1 {&ld(&v_e)} add {&st(&v_e)}

                // the fields
                {&ld(&v_p)} read_mem 1 pop 1 {&st(&v_se)}
                {&ld(&v_p)} addi 1 read_mem 1 pop 1 {&st(&v_m)}
                {&ld(&v_p)} {&ld(&v_se)} add addi 1 read_mem 1 pop 1 {&st(&v_d)}
                {&ld(&v_p)} {&ld(&v_se)} add addi 2 read_mem 1 pop 1 {&st(&v_log)}
                {&ld(&v_p)} {&ld(&v_se)} add addi 3 read_mem 1 pop 1 {&st(&v_o)}

                // well formed: 4 ≤ log2|L| ≤ 31, o ≠ 0, 8 ≤ d ≤ |L|/2, 1 ≤ m < d;
                // given d ≥ 8, d ≤ |L|/2 implies log2|L| ≥ 4
                push {MAX_LOG2_DOMAIN_LENGTH + 1} {&ld(&v_log)} lt assert error_id {malformed}
                {&ld(&v_log)} push 3 lt assert error_id {malformed}
                {&ld(&v_o)} push 0 eq push 0 eq assert error_id {malformed}
                {&ld(&v_d)} push {folding_factor - 1} lt assert error_id {malformed}
                {&ld(&v_d)} {&ld(&v_log)} addi -1 push 2 pow lt push 0 eq assert error_id {malformed}
                {&ld(&v_m)} push 0 eq push 0 eq assert error_id {malformed}
                {&ld(&v_d)} {&ld(&v_m)} lt assert error_id {malformed}

                // no point in L: x^|L| ≠ o^|L|
                {&ld(&v_log)} addi -1 push 2 pow {&ld(&v_o)} pow dup 0 mul {&st(&v_ol)}
                {&ld(&v_m)} {&ld(&v_p)} addi 5
                call {label("points_loop")}
                pop 2

                // direct: L = D and d - m ≤ d_y
                {&ld(&v_d)} {&ld(&v_m)} push -1 mul add {&st(&v_q)}
                {&ld(&v_log)} {&ld(&v_log2d)} eq
                {&ld(&v_o)} {&ld(&v_doff)} eq mul
                {&ld(&v_q)} {&ld(&v_dy)} lt push 0 eq mul
                push 1 swap 1
                skiz call {label("plan_direct")}
                skiz call {label("plan_fold")}

                // the entry
                {&ld(&v_p)} {&ld(&v_entry)} addi {plan::POINTER} write_mem 1 pop 1
                {&ld(&v_j)} addi 1 {&st(&v_j)}
                recurse

            // _ count *x → _ 0 *x_end, for the points x of the pairs
            {label("points_loop")}:
                dup 1 push 0 eq skiz return
                {&ld(&v_log)} addi -1 push 2 pow
                dup 1 {&read_xfe}
                call {xfe_pow}
                dup 2 dup 2 dup 2 xx_mul
                {&ld(&v_ol)} push -1 mul add
                x_invert pop 3
                addi 6 swap 1 addi -1 swap 1
                recurse

            {label("plan_direct")}:
                pop 1
                push 0 {&ld(&v_entry)} addi {plan::KIND} write_mem 1 pop 1
                {&ld(&v_ndirect)} addi 1 {&st(&v_ndirect)}
                push 0
                return

            {label("plan_fold")}:
                // B: d - m rounded up to a multiple of k
                {&ld(&v_q)} addi {folding_factor - 1} push {u32::MAX - (folding_factor as u32 - 1)} and {&st(&v_b)}

                // L^k and D are disjoint: (o^k/o_D)^(2^max(log2|L| - 3, log2|D|)) ≠ 1
                {&ld(&v_log)} addi -3 {&ld(&v_log2d)} lt
                {&ld(&v_log)} addi -3 {&ld(&v_log2d)} push -1 mul add mul
                {&ld(&v_log2d)} add
                addi -1 push 2 pow
                push {folding_factor} {&ld(&v_o)} pow {&ld(&v_doff)} invert mul
                pow dup 0 mul
                push 1 eq push 0 eq assert error_id {unsupported}

                // B/k ≤ |D|
                {&ld(&v_b)} push {bfe!(folding_factor as u64).inverse()} mul {&st(&v_fb)}
                {&ld(&v_fb)} {&ld(&v_dlen)} lt push 0 eq assert error_id {unsupported}

                // the numbers of queries and of out-of-domain points
                push {t_queries.write_address()}
                {&ld(&v_log)} {&ld(&v_b)} push 2 mul addi -1 log_2_floor push -1 mul add
                add read_mem 1 pop 1 {&st(&v_nq)}
                {&ld(&v_nq)} push {UNSUPPORTED} eq push 0 eq assert error_id {unsupported}
                push {t_ood.write_address()}
                {&ld(&v_fb)} push 2 mul addi -1 log_2_floor
                dup 0 push {TABLE_WIDTH} mul
                {&ld(&v_log2d)} pick 2 push -1 mul add
                add add read_mem 1 pop 1 {&st(&v_nood)}
                {&ld(&v_nood)} push {UNSUPPORTED} eq push 0 eq assert error_id {unsupported}

                // the queries fit into L^k, the points into B/k, and the
                // quotient's degree bound under d_y, for at least s + 1 points
                {&ld(&v_nq)} {&ld(&v_log)} addi -3 push 2 pow lt push 0 eq assert error_id {unsupported}
                {&ld(&v_fb)} {&ld(&v_nq)} {&ld(&v_nood)} add lt assert error_id {unsupported}
                {&ld(&v_fb)} {&ld(&v_nood)} addi 1 push -1 mul add
                {&ld(&v_dy)} lt push 0 eq assert error_id {unsupported}

                push 1 {&ld(&v_entry)} addi {plan::KIND} write_mem 1 pop 1
                {&ld(&v_nfold)} addi 1 {&st(&v_nfold)}
                return
        );

        // Load the fields of the obligation of plan entry `v_entry`.
        let load_obligation = triton_asm!(
            {&ld(&v_entry)} addi {plan::POINTER} read_mem 1 pop 1 {&st(&v_p)}
            {&ld(&v_p)} read_mem 1 pop 1 {&st(&v_se)}
            {&ld(&v_p)} addi 1 read_mem 1 pop 1 {&st(&v_m)}
            {&ld(&v_p)} {&ld(&v_se)} add addi 1 read_mem 1 pop 1 {&st(&v_d)}
            {&ld(&v_p)} {&ld(&v_se)} add addi 2 read_mem 1 pop 1 {&st(&v_log)}
            {&ld(&v_p)} {&ld(&v_se)} add addi 3 read_mem 1 pop 1 {&st(&v_o)}
            {&ld(&v_d)} {&ld(&v_m)} push -1 mul add {&st(&v_q)}
        );
        // _ → _, a new column at v_col
        let new_column = triton_asm!(
            {&ld(&v_page)} {&ld(&v_ncols)} push {col::SIZE} mul add {&st(&v_col)}
            {&ld(&v_ncols)} addi 1 {&st(&v_ncols)}
        );
        // Fill the column at v_col from the obligation at v_p, with κ, ψ and
        // the exponent on the stack: _ [κ] [ψ] exp → _
        let fill_obligation_column = triton_asm!(
            {&col_field(col::EXP)} write_mem 1 pop 1
            {&col_field(col::PSI)} {&write_xfe}
            {&col_field(col::KAPPA)} {&write_xfe}
            {&ld(&v_m)} {&col_field(col::M)} write_mem 1 pop 1
            {&ld(&v_p)} addi 2 {&col_field(col::PAIRS)} write_mem 1 pop 1
            {&ld(&v_p)} addi 2 {&ld(&v_m)} call {label("weights")}
            {&col_field(col::WEIGHTS)} write_mem 1 pop 1
            {&ld(&v_p)} {&ld(&v_se)} add addi 8 read_mem 5 pop 1
            {&col_field(col::ROOT)} write_mem 5 pop 1
        );

        // Pass 2: the direct obligations.
        let direct = triton_asm!(
            {label("direct")}:
                push 2 call {sample_scalars}
                dup 0 addi 1 {&read_xfe} {&st(&v_theta)}
                addi 4 {&read_xfe} {&st(&v_psi)}
                push 0 push 0 push 1 {&st(&v_wpow)}
                push 0 {&st(&v_j)}
                call {label("direct_loop")}
                return

            {label("direct_loop")}:
                {&ld(&v_j)} {&ld(&v_nobl)} eq skiz return
                {&ld(&v_page)} addi {PLAN_OFFSET} {&ld(&v_j)} push {plan::SIZE} mul add {&st(&v_entry)}
                {&ld(&v_entry)} addi {plan::KIND} read_mem 1 pop 1
                push 0 eq skiz call {label("direct_column")}
                {&ld(&v_j)} addi 1 {&st(&v_j)}
                recurse

            {label("direct_column")}:
                {&load_obligation}
                {&new_column}
                {&ld(&v_wpow)} {&ld(&v_theta)} xx_mul {&st(&v_wpow)}
                {&ld(&v_wpow)}
                {&ld(&v_psi)}
                {&ld(&v_dy)} {&ld(&v_q)} push -1 mul add addi 1
                {&fill_obligation_column}
                return
        );

        // Per point x_i = r·ω_k^i of the coset of a query: authenticate the
        // value, and add y_i·x_i/(z - x_i) to the sum.
        let coset_points = (0..folding_factor)
            .flat_map(|i| {
                triton_asm!(
                    // the Merkle path of leaf q + i·|L^k|
                    push 1 {&ld(&v_log)} addi -1 push 2 pow push 2 mul
                    {&ld(&v_u)} {&ld(&v_n)} add addi 1 read_mem 1 pop 1 add
                    {&ld(&v_lk)} push {i} mul add
                    {&ld(&v_vals)} {&ld(&v_n)} push {3 * folding_factor} mul add addi {1 + 3 * i}
                    call {label("verify_leaf")}

                    // y_i·x_i/(z - x_i)
                    push {scratch_col.write_address()} {&ld(&v_xi_pt)}
                    {&ld(&v_vals)} {&ld(&v_n)} push {3 * folding_factor} mul add addi {1 + 3 * i}
                    {&read_xfe}
                    call {label("term")}
                    {&ld(&v_xi_pt)} xb_mul
                    {&ld(&v_z)} {&ld(&v_xi_pt)} push -1 mul add
                    x_invert xx_mul
                    {&ld(&v_fsum)} xx_add {&st(&v_fsum)}
                    {&ld(&v_xi_pt)} {&ld(&v_omega8)} mul {&st(&v_xi_pt)}
                )
            })
            .collect::<Vec<_>>();

        // Pass 3: one fold round per obligation that is not direct.
        let folds = triton_asm!(
            {label("folds")}:
                push 0 {&st(&v_j)}
                call {label("fold_loop")}
                return

            {label("fold_loop")}:
                {&ld(&v_j)} {&ld(&v_nobl)} eq skiz return
                {&ld(&v_page)} addi {PLAN_OFFSET} {&ld(&v_j)} push {plan::SIZE} mul add {&st(&v_entry)}
                {&ld(&v_entry)} addi {plan::KIND} read_mem 1 pop 1
                skiz call {label("fold_round")}
                {&ld(&v_j)} addi 1 {&st(&v_j)}
                recurse

            {label("fold_round")}:
                {&load_obligation}
                {&ld(&v_q)} addi {folding_factor - 1} push {u32::MAX - (folding_factor as u32 - 1)} and {&st(&v_b)}
                {&ld(&v_b)} push {bfe!(folding_factor as u64).inverse()} mul {&st(&v_fb)}
                push {t_queries.write_address()}
                {&ld(&v_log)} {&ld(&v_b)} push 2 mul addi -1 log_2_floor push -1 mul add
                add read_mem 1 pop 1 {&st(&v_nq)}
                push {t_ood.write_address()}
                {&ld(&v_fb)} push 2 mul addi -1 log_2_floor
                dup 0 push {TABLE_WIDTH} mul
                {&ld(&v_log2d)} pick 2 push -1 mul add
                add add read_mem 1 pop 1 {&st(&v_nood)}
                {&ld(&v_log)} addi -3 push 2 pow {&st(&v_lk)}

                // θ, ψ, z; the root of g; the out-of-domain points and values
                push 3 call {sample_scalars}
                dup 0 addi 1 {&read_xfe} {&st(&v_theta)}
                dup 0 addi 4 {&read_xfe} {&st(&v_psi)}
                addi 7 {&read_xfe} {&st(&v_z)}
                {&ld(&v_piter)} call {next_as_merkle_root} {&st(&v_groot)}
                {&ld(&v_nood)} call {sample_scalars} {&st(&v_oodp)}
                {&ld(&v_piter)} call {next_as_ood_values} {&st(&v_oodv)}
                {&ld(&v_oodv)} read_mem 1 pop 1 {&ld(&v_nood)} eq assert error_id {wrong_number}

                // the distinct queries, in order of first occurrence
                {&ld(&v_nq)} {&ld(&v_lk)} call {sample_indices} {&st(&v_idx)}
                call {label("dedup")}

                // the member's values at the cosets of the queries
                {&ld(&v_piter)} call {next_as_values} {&st(&v_vals)}
                {&ld(&v_vals)} read_mem 1 pop 1 {&ld(&v_nu)} push {folding_factor} mul eq
                assert error_id {wrong_number}
                {&ld(&v_piter)} call {next_as_auth} pop 1

                // the member's batch, in the scratch column
                push {scratch_col.write_address()} {&st(&v_col)}
                {&ld(&v_theta)}
                {&ld(&v_psi)}
                {&ld(&v_b)} {&ld(&v_q)} push -1 mul add addi 1
                {&fill_obligation_column}

                push 1 call {sample_scalars} addi 1 {&read_xfe} {&st(&v_psi)}

                // the pairs of g: out-of-domain points, then the queries
                {&ld(&v_nood)} {&ld(&v_nu)} add {&st(&v_s)}
                {&ld(&v_bump)} {&st(&v_gp)}
                {&ld(&v_bump)} {&ld(&v_s)} push 6 mul add {&st(&v_bump)}
                push 0 {&st(&v_n)}
                call {label("ood_pairs_loop")}

                push 32 {&ld(&v_log)} push -1 mul add push 2 pow push {root_of_unity_2_32} pow {&st(&v_omega)}
                {&ld(&v_lk)} {&ld(&v_omega)} pow {&st(&v_omega8)}
                {&ld(&v_p)} {&ld(&v_se)} add addi 4 {&st(&v_mroot)}
                push 0 {&st(&v_n)}
                call {label("query_loop")}

                // the column of g
                {&new_column}
                push 0 push 0 push 1 {&col_field(col::KAPPA)} {&write_xfe}
                {&ld(&v_psi)} {&col_field(col::PSI)} {&write_xfe}
                {&ld(&v_dy)} {&ld(&v_fb)} push -1 mul add {&ld(&v_s)} add addi 1
                {&col_field(col::EXP)} write_mem 1 pop 1
                {&ld(&v_s)} {&col_field(col::M)} write_mem 1 pop 1
                {&ld(&v_gp)} {&col_field(col::PAIRS)} write_mem 1 pop 1
                {&ld(&v_gp)} {&ld(&v_s)} call {label("weights")}
                {&col_field(col::WEIGHTS)} write_mem 1 pop 1
                {&ld(&v_groot)} addi 4 read_mem 5 pop 1
                {&col_field(col::ROOT)} write_mem 5 pop 1
                return

            {label("ood_pairs_loop")}:
                {&ld(&v_n)} {&ld(&v_nood)} eq skiz return
                {&ld(&v_oodv)} {&ld(&v_n)} push 3 mul add addi 1 {&read_xfe}
                {&ld(&v_gp)} {&ld(&v_n)} push 6 mul add {&write_xfe}
                {&ld(&v_oodp)} {&ld(&v_n)} push 3 mul add addi 1 {&read_xfe}
                {&ld(&v_gp)} {&ld(&v_n)} push 6 mul add addi 3 {&write_xfe}
                {&ld(&v_n)} addi 1 {&st(&v_n)}
                recurse

            // Per distinct query: authenticate the k values, then fold them.
            {label("query_loop")}:
                {&ld(&v_n)} {&ld(&v_nu)} eq skiz return
                {&ld(&v_u)} {&ld(&v_n)} add addi 1 read_mem 1 pop 1
                {&ld(&v_omega)} pow {&ld(&v_o)} mul {&st(&v_r)}
                push {folding_factor} {&ld(&v_r)} pow {&st(&v_r8)}
                {&ld(&v_r)} {&st(&v_xi_pt)}
                push 0 push 0 push 0 {&st(&v_fsum)}
                {&coset_points}

                // the pair (r^k, (z^k - r^k)/(k·r^k)·Σ_i y_i·x_i/(z - x_i))
                {&ld(&v_fsum)}
                {&ld(&v_z)} dup 2 dup 2 dup 2 xx_mul dup 2 dup 2 dup 2 xx_mul dup 2 dup 2 dup 2 xx_mul
                {&ld(&v_r8)} push -1 mul add
                {&ld(&v_r8)} push {folding_factor} mul invert xb_mul
                xx_mul
                {&ld(&v_gp)} {&ld(&v_nood)} {&ld(&v_n)} add push 6 mul add {&write_xfe}
                push 0 push 0 {&ld(&v_r8)}
                {&ld(&v_gp)} {&ld(&v_nood)} {&ld(&v_n)} add push 6 mul add addi 3 {&write_xfe}
                {&ld(&v_n)} addi 1 {&st(&v_n)}
                recurse

            // The distinct indices of the list at v_idx, in order of first
            // occurrence, as a list at v_u with length v_nu.
            {label("dedup")}:
                {&ld(&v_bump)} {&st(&v_u)}
                push 0 {&st(&v_nu)}
                push 0 {&st(&v_da)}
                call {label("dedup_outer")}
                {&ld(&v_nu)} {&ld(&v_u)} write_mem 1 pop 1
                {&ld(&v_bump)} {&ld(&v_nu)} add addi 1 {&st(&v_bump)}
                return

            {label("dedup_outer")}:
                {&ld(&v_da)} {&ld(&v_nq)} eq skiz return
                {&ld(&v_idx)} {&ld(&v_da)} add addi 1 read_mem 1 pop 1 {&st(&v_dv)}
                push 0 {&st(&v_found)}
                push 0 {&st(&v_db)}
                call {label("dedup_inner")}
                {&ld(&v_found)} push 0 eq skiz call {label("dedup_push")}
                {&ld(&v_da)} addi 1 {&st(&v_da)}
                recurse

            {label("dedup_inner")}:
                {&ld(&v_db)} {&ld(&v_nu)} eq skiz return
                {&ld(&v_u)} {&ld(&v_db)} add addi 1 read_mem 1 pop 1
                {&ld(&v_dv)} eq {&ld(&v_found)} add {&st(&v_found)}
                {&ld(&v_db)} addi 1 {&st(&v_db)}
                recurse

            {label("dedup_push")}:
                {&ld(&v_dv)} {&ld(&v_u)} {&ld(&v_nu)} add addi 1 write_mem 1 pop 1
                {&ld(&v_nu)} addi 1 {&st(&v_nu)}
                return
        );

        // The weights ξ^(b+1)·κ of the columns: the direct columns are those of
        // word 0, if there are any.
        let kappas = triton_asm!(
            {label("kappas")}:
                push 1 call {sample_scalars} addi 1 {&read_xfe} {&st(&v_xi)}
                {&ld(&v_xi)} {&st(&v_wpow)}
                {&ld(&v_ndirect)} push 0 eq push 0 eq
                skiz call {label("kappas_next")}
                push 0 {&st(&v_c)}
                call {label("kappas_loop")}
                return

            {label("kappas_next")}:
                {&ld(&v_wpow)} {&ld(&v_xi)} xx_mul {&st(&v_wpow)}
                return

            {label("kappas_loop")}:
                {&ld(&v_c)} {&ld(&v_ncols)} eq skiz return
                {&ld(&v_page)} {&ld(&v_c)} push {col::SIZE} mul add {&st(&v_col)}
                {&ld(&v_ndirect)} {&ld(&v_c)} lt
                push 1 swap 1
                skiz call {label("kappa_direct")}
                skiz call {label("kappa_fold")}
                {&ld(&v_c)} addi 1 {&st(&v_c)}
                recurse

            {label("kappa_direct")}:
                pop 1
                {&col_field(col::KAPPA)} {&read_xfe} {&ld(&v_xi)} xx_mul
                {&col_field(col::KAPPA)} {&write_xfe}
                push 0
                return

            {label("kappa_fold")}:
                {&ld(&v_wpow)} {&col_field(col::KAPPA)} {&write_xfe}
                call {label("kappas_next")}
                return
        );

        let openings = triton_asm!(
            {label("open_loop")}:
                {&ld(&v_c)} {&ld(&v_ncols)} eq skiz return
                {&ld(&v_page)} {&ld(&v_c)} push {col::SIZE} mul add {&st(&v_col)}
                {&ld(&v_piter)} call {next_as_values} {&st(&v_ovals)}
                {&ld(&v_ovals)} read_mem 1 pop 1 {&ld(&v_numq)} eq assert error_id {wrong_number}
                {&ld(&v_piter)} call {next_as_auth} pop 1
                {&ld(&v_ovals)} addi 1 {&col_field(col::OPENED)} write_mem 1 pop 1
                {&col_field(col::ROOT)} {&st(&v_mroot)}
                push 0 {&st(&v_t)}
                call {label("open_leaf_loop")}
                {&ld(&v_c)} addi 1 {&st(&v_c)}
                recurse

            {label("open_leaf_loop")}:
                {&ld(&v_t)} {&ld(&v_numq)} eq skiz return
                push 1
                {&ld(&v_frev)} {&ld(&v_t)} push {EXTENSION_DEGREE + 1} mul add addi {EXTENSION_DEGREE + 1}
                read_mem 1 pop 1 {&ld(&v_dlen)} add
                {&ld(&v_ovals)} {&ld(&v_t)} push 3 mul add addi 1
                call {label("verify_leaf")}
                {&ld(&v_t)} addi 1 {&st(&v_t)}
                recurse

            // _ [acc] → _ [acc + Σ_c term_c]
            {label("term_all_loop")}:
                {&ld(&v_c)} {&ld(&v_ncols)} eq skiz return
                {&ld(&v_page)} {&ld(&v_c)} push {col::SIZE} mul add {&st(&v_col)}
                {&ld(&v_col)} {&ld(&v_mx)}
                {&col_field(col::OPENED)} read_mem 1 pop 1 {&ld(&v_cursor)} push 3 mul add
                {&read_xfe}
                call {label("term")}
                xx_add
                {&ld(&v_c)} addi 1 {&st(&v_c)}
                recurse
        );

        let subroutines = triton_asm!(
            // _ 1 node_index *leaf → _, against the root at *v_mroot
            {label("verify_leaf")}:
                push 0 push 0 pick 2 {&read_xfe}
                call {label("traverse")}
                pick 5 pop 1 pick 5 pop 1
                {&ld(&v_mroot)} addi 4 read_mem 5 pop 1
                assert_vector error_id {Self::WRONG_ROOT}
                pop 5
                return

            {label("traverse")}:
                merkle_step
                recurse_or_return

            // _ *col x [u] → _ [term]
            {label("term")}:
                {&st(&v_tu)} {&st(&v_tx)} {&st(&v_tcol)}
                {&ld(&v_tcol)} addi {col::M} read_mem 1 pop 1
                {&ld(&v_tcol)} addi {col::PAIRS} read_mem 1 pop 1
                {&ld(&v_tcol)} addi {col::WEIGHTS} read_mem 1 pop 1
                push 0 push 0 push 0
                call {label("term_loop")}
                pick 5 pop 1 pick 4 pop 1 pick 3 pop 1
                {&ld(&v_tcol)} addi {col::PSI} {&read_xfe} {&ld(&v_tx)} xb_mul
                dup 2 dup 2 dup 2 push -1 add
                push 0 eq swap 1 push 0 eq mul swap 1 push 0 eq mul
                push 1 swap 1
                skiz call {label("geometric_one")}
                skiz call {label("geometric")}
                xx_mul
                {&ld(&v_tcol)} addi {col::KAPPA} {&read_xfe} xx_mul
                return

            // _ count *pair *w [acc] → _ 0 *pair_end *w_end [acc']
            {label("term_loop")}:
                dup 5 push 0 eq skiz return
                dup 4 addi 3 {&read_xfe} {&neg_xfe}
                {&ld(&v_tx)} add
                x_invert
                dup 7 {&read_xfe} {&neg_xfe}
                {&ld(&v_tu)} xx_add
                xx_mul
                dup 6 {&read_xfe}
                xx_mul xx_add
                pick 3 addi 3 place 3
                pick 4 addi 6 place 4
                pick 5 addi -1 place 5
                recurse

            // _ [t] 1 → _ [e] 0, if t = 1
            {label("geometric_one")}:
                pop 4
                push 0 push 0 {&ld(&v_tcol)} addi {col::EXP} read_mem 1 pop 1
                push 0
                return

            // _ [t] → _ [(1 - t^e)/(1 - t)]
            {label("geometric")}:
                dup 2 dup 2 dup 2 {&neg_xfe} push 1 add x_invert {&st(&v_ginv)}
                {&ld(&v_tcol)} addi {col::EXP} read_mem 1 pop 1 place 3
                call {xfe_pow}
                {&neg_xfe} push 1 add
                {&ld(&v_ginv)} xx_mul
                return

            // _ *pairs m → _ *weights, w_i = 1/∏_{l≠i}(x_i - x_l)
            {label("weights")}:
                {&st(&v_wm)} {&st(&v_wpairs)}
                {&ld(&v_bump)} {&st(&v_wout)}
                {&ld(&v_bump)} {&ld(&v_wm)} push 3 mul add {&st(&v_bump)}
                push 0 {&st(&v_wi)}
                call {label("weights_outer")}
                {&ld(&v_wout)}
                return

            {label("weights_outer")}:
                {&ld(&v_wi)} {&ld(&v_wm)} eq skiz return
                push 0 push 0 push 1
                push 0 {&st(&v_wl)}
                call {label("weights_inner")}
                x_invert
                {&ld(&v_wout)} {&ld(&v_wi)} push 3 mul add {&write_xfe}
                {&ld(&v_wi)} addi 1 {&st(&v_wi)}
                recurse

            // _ [prod] → _ [prod·∏_l ((x_i - x_l) + [l = i])]
            {label("weights_inner")}:
                {&ld(&v_wl)} {&ld(&v_wm)} eq skiz return
                {&ld(&v_wpairs)} {&ld(&v_wi)} push 6 mul add addi 3 {&read_xfe}
                {&ld(&v_wpairs)} {&ld(&v_wl)} push 6 mul add addi 3 {&read_xfe}
                {&neg_xfe} xx_add
                {&ld(&v_wl)} {&ld(&v_wi)} eq add
                xx_mul
                {&ld(&v_wl)} addi 1 {&st(&v_wl)}
                recurse
        );

        [
            entry_points,
            setup,
            plan_code,
            direct,
            folds,
            kappas,
            openings,
            subroutines,
        ]
        .concat()
    }
}
