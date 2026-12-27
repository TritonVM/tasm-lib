//! The obligation rounds of [`StarkVerify`](super::stark_verify::StarkVerify):
//! how the recursive verifier decides the evaluation obligations of a claim,
//! as `triton_vm::stark::ObligationCheck` does.
//!
//! The snippet has four entry points, which share static memory:
//!
//! - [`ObligationRounds::store_claim_label`] remembers the claim;
//! - the entrypoint runs the obligation rounds, right before the low-degree
//!   test;
//! - [`ObligationRounds::openings_label`] authenticates the leaves that the
//!   rounds read, and reads and authenticates the openings of the committed
//!   words, right after those of the quotient segments;
//! - [`ObligationRounds::term_label`] adds `Σ_b ξ^(b+1)·h_b(x)` to the DEEP
//!   value at the point `x` of the current query of the main loop.
//!
//! Each committed word is a *column*: the codewords of a direct obligation,
//! or the word `g` of an obligation round. At a point `x` of `D` with opened
//! row `(u_0, …, u_{c-1})`, column `c` contributes
//!
//! ```text
//! κ_c · G(ψ_c·x, e_c) · Σ_i w_i·(U - V_i)/(x - x_i)
//! ```
//!
//! with `U = Σ_l τ_c^l·u_l` and `V_i = Σ_l τ_c^l·v_{i,l}` for the points `x_i`
//! and values `v_{i,l}`, `w_i = 1/∏_{k≠i}(x_i - x_k)` the barycentric weights,
//! and `G(t, e) = Σ_{n<e} t^n` the factor of the degree correction. The sum is
//! `Σ_l τ_c^l·(u_l - Ans_l(x))/Z(x)`, the quotient of the Rust verifier, in
//! barycentric form.
//!
//! The main loop evaluates the term of a column as
//! `G(ψ_c·x, e_c) · Σ_i (Σ_l c_{i,l}·u_l + n_i)/(x - x_i)` with
//! `c_{i,l} = κ_c·w_i·τ_c^l` and `n_i = -κ_c·w_i·V_i`, which the snippet computes
//! once per column after the last challenge, so that the inner sum is one
//! `xx_dot_step` per entry of the row. It skips `G` if `e_c = 1`.
//!
//! If every column has `e_c = 1`, the snippet sums the terms by point instead:
//! the openings add `Σ_l c_{i,l}·u_{q,l}` of every column with the point
//! `x_i = p` into an array `A_p`, starting from `N_p = Σ n_i`, and the main
//! loop adds `A_p[q]/(x - p)` for each distinct point `p`, one inversion per
//! point and query. If every column is direct, with the same `e_c = e ∈ {2, 3}`,
//! then every column has the same factor `G(ψ·x, e)`, since the direct columns
//! share `ψ`, and the main loop adds `G(ψ·x, e)·Σ_p A_p[q]/(x - p)`, with
//! `G(t, e) = 1 + t·(1 + b·t)` for `b = 1` if `e = 3` and `b = 0` if `e = 2`.
//!
//! A leaf is the hash of a row, and hashing overwrites the sponge. So the
//! rounds only record the leaves of the obligations' trees that they read, and
//! [`ObligationRounds::openings_label`] authenticates them, after the last
//! challenge.

use triton_vm::obligation::MAX_LOG2_DOMAIN_LENGTH;
use triton_vm::obligation::MAX_NUM_OBLIGATIONS;
use triton_vm::obligation::MAX_OBLIGATION_ITEM_LEN;
use triton_vm::obligation::MAX_OBLIGATIONS_PROOF_LEN;
use triton_vm::prelude::*;
use triton_vm::proof_item::ProofItemVariant;
use twenty_first::math::traits::PrimitiveRootOfUnity;
use twenty_first::math::x_field_element::EXTENSION_DEGREE;
use twenty_first::tip5::RATE;

use crate::arithmetic::xfe::mod_pow_u32::XfeModPowU32;
use crate::hashing::algebraic_hasher::hash_varlen::HashVarlen;
use crate::hashing::algebraic_hasher::sample_indices::SampleIndices;
use crate::hashing::algebraic_hasher::sample_scalars::SampleScalars;
use crate::library::StaticAllocation;
use crate::memory::dyn_malloc::DynMalloc;
use crate::prelude::*;
use crate::verifier::plonk::air_inputs::AppendRegion;
use crate::verifier::plonk::air_inputs::record;
use crate::verifier::plonk::deferred::scalar;
use crate::verifier::sample_outside_base_field::SamplePointsOutsideBaseField;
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
    pub const WIDTH: usize = 16;
    pub const TAU: usize = 17;
    /// `3·WIDTH`, the words of a row.
    pub const STRIDE: usize = 20;
    /// For each point `x_i`, `6 + STRIDE` words: `-x_i`, `-κ·w_i·V_i`, and
    /// the coefficients `κ·w_i·τ^l` of the row's entries, `l < WIDTH`.
    pub const TERMS: usize = 21;
    /// For each point, two words: the record of its group of equal points,
    /// and 1 if this point created the group.
    pub const GROUPS: usize = 22;
    pub const SIZE: usize = 23;
}

/// The fields of the record of a group of equal points, by offset.
mod group {
    /// `-p`, for the point `p` of the group.
    pub const MINUS_POINT: usize = 0;
    /// `Σ n_i` over the points `x_i = p` of all columns.
    pub const N: usize = 3;
    /// The array `A`, three words per query.
    pub const ARRAY: usize = 6;
    pub const SIZE: usize = 7;
}

/// The widths of rows for which the dot products are unrolled.
const MAX_UNROLLED_WIDTH: usize = 9;

/// The widths of rows that have their own leaf loop: rows of at most three
/// chunks.
const MAX_UNROLLED_LEAF_WIDTH: usize = 10;

/// The fields of the plan entry of an obligation, by offset.
mod plan {
    pub const KIND: usize = 0;
    pub const POINTER: usize = 1;
    /// For an obligation with a round: the list of its distinct queries, and
    /// the values the round read at them.
    pub const QUERIES: usize = 2;
    pub const VALUES: usize = 3;
    pub const SIZE: usize = 16;
}

/// Where the groups of points, the plan and the bump allocator start in the
/// page of the snippet.
const GROUP_OFFSET: u64 = 1 << 21;
const PLAN_OFFSET: u64 = 1 << 22;
const BUMP_OFFSET: u64 = 1 << 23;
const _: () = assert!((MAX_NUM_OBLIGATIONS * col::SIZE) as u64 <= GROUP_OFFSET);
/// The most points of all columns together for which the verifier groups the
/// points.
const MAX_GROUPED_POINTS: u64 = 1 << 16;
const _: () = assert!(GROUP_OFFSET + MAX_GROUPED_POINTS * group::SIZE as u64 <= PLAN_OFFSET);
const _: () = assert!(PLAN_OFFSET + (MAX_NUM_OBLIGATIONS * plan::SIZE) as u64 <= BUMP_OFFSET);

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

    /// For a verifier that defers the AIR: `_ *record → _`. Writes the
    /// scalars of the term of the obligations to the record, and adds the
    /// term to its key, see [`deferred`](super::plonk::deferred). Crashes if
    /// the term has no such form.
    pub fn term_scalars_label(&self) -> String {
        format!("{}_term_scalars", self.entrypoint())
    }

    /// For a verifier that defers the AIR, after the openings:
    /// `_ *record → _`. Appends the array of every group of the term to
    /// the regions of the record.
    pub fn term_regions_label(&self) -> String {
        format!("{}_term_regions", self.entrypoint())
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
        let append_region = library.import(Box::new(AppendRegion));
        let sample_scalars = library.import(Box::new(SampleScalars));
        let sample_points = library.import(Box::new(SamplePointsOutsideBaseField));
        let sample_indices = library.import(Box::new(SampleIndices));
        let hash_varlen = library.import(Box::new(HashVarlen));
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
        let v_nround = var(1);
        let v_dlen = var(1);
        let v_log2d = var(1);
        let v_doff = var(1);
        let v_dy = var(1);
        let v_t0 = var(1);
        let v_proof_len = var(1);
        let v_numq = var(1);
        let v_cursor = var(1);
        let v_frev = var(1);
        let t_queries = var(TABLE_WIDTH as u32);
        let t_ood = var((TABLE_WIDTH * TABLE_WIDTH) as u32);
        let v_tables = var(1);

        // plan
        let v_j = var(1);
        let v_e = var(1);
        let v_entry = var(1);
        let v_p = var(1);
        let v_pp = var(1);
        let v_f = var(1);
        let v_nv = var(1);
        let v_width = var(1);
        let v_m = var(1);
        let v_d = var(1);
        let v_log = var(1);
        let v_o = var(1);
        let v_rho = var(1);
        let v_q = var(1);
        let v_b = var(1);
        let v_nq = var(1);
        let v_nood = var(1);
        let v_ol = var(1);

        // rounds
        let v_theta = var(3);
        let v_psi = var(3);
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
        let v_n = var(1);
        let v_r = var(1);
        let v_xi_pt = var(1);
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
        let v_ctau = var(3);
        let v_tau = var(3);
        let v_pi = var(1);
        let v_pairs = var(1);
        let v_owidth = var(1);

        // grouped points
        let v_fast = var(1);
        let v_tot = var(1);
        let v_groups = var(1);
        let v_gend = var(1);
        let v_new = var(1);
        let v_grec = var(1);
        let v_c0 = var(1);
        let v_var = var(1);
        let v_os = var(1);
        let v_gn = var(3);
        let v_term1 = var(1);
        let v_fastg = var(1);
        let v_same = var(1);
        let v_e0 = var(1);
        let v_gb = var(1);
        let v_psid = var(3);
        // the record of a verifier that defers the AIR
        let v_record = var(1);

        let ld = |a: &StaticAllocation| triton_asm!(push {a.read_address()} read_mem {a.num_words()} pop 1);
        let st = |a: &StaticAllocation| triton_asm!(push {a.write_address()} write_mem {a.num_words()} pop 1);
        // _ *x → _ [x], for an extension-field element at *x
        let read_xfe = triton_asm!(addi {EXTENSION_DEGREE - 1} read_mem {EXTENSION_DEGREE} pop 1);
        // _ [x] *x → _
        let write_xfe = triton_asm!(write_mem {EXTENSION_DEGREE} pop 1);
        // _ → _ *field, of the column at v_col
        let col_field = |field: usize| triton_asm!({&ld(&v_col)} addi {field});
        let neg_xfe = triton_asm!(push -1 xb_mul);
        // _ [x] → _ b, with b = 1 if x ≠ 0
        let xfe_nonzero = triton_asm!(
            push 0 eq swap 1 push 0 eq mul swap 1 push 0 eq mul push 0 eq
        );

        let ldt_domain_length = stir::param::DOMAIN_LENGTH;
        let ldt_domain_offset = stir::param::DOMAIN_OFFSET;
        let inverse_expansion = bfe!(1_u64 << self.stark.log2_ldt_expansion_factor).inverse();
        let root_of_unity_2_32 = BFieldElement::primitive_root_of_unity(1 << 32).unwrap();

        let malformed = Self::MALFORMED_OBLIGATION;
        let unsupported = Self::UNSUPPORTED_OBLIGATION;
        let wrong_number = Self::WRONG_NUMBER_OF_VALUES;

        // Authentication of the opened rows of a column, one loop per
        // remainder `r` of the row length modulo the rate. Each loop hashes a
        // row as `hash_varlen` does: `k` full chunks from memory, then the
        // last `r` words with the padding, a one and zeros, from a buffer.
        let buffer = library.kmalloc(RATE as u32).write_address();
        let leaf_label = |r: usize| format!("{entrypoint}_leaf_loop_{r}");
        let open_label = |r: usize| format!("{entrypoint}_open_{r}");
        let mut dispatch_leaves = vec![];
        let mut leaf_loops = triton_asm!(
            // _ k g g g g p → _ 0 g' g' g' g' (p + 10·k)
            {label("absorb_k")}:
                dup 5 push 0 eq skiz return
                sponge_absorb_mem
                pick 5 addi -1 place 5
                recurse
        );
        for r in 0..RATE {
            let words = |op: &str| {
                (0..r)
                    .collect::<Vec<_>>()
                    .chunks(5)
                    .map(|c| format!("{op} {}", c.len()))
                    .collect::<Vec<_>>()
                    .join(" ")
            };
            let (read_r, write_r) = (words("read_mem"), words("write_mem"));
            // _ g g g g p → _, absorbing the last r words and the padding
            let last_chunk = if r == 0 {
                triton_asm!(pop 1 push {buffer} sponge_absorb_mem pop 5)
            } else {
                let copy = format!(
                    "addi {} {read_r} pop 1 push {buffer} {write_r} pop 1",
                    r - 1
                );
                let copy = triton_asm!({ copy });
                triton_asm!({&copy} push {buffer} sponge_absorb_mem pop 5)
            };
            let padding = [vec![bfe!(1)], vec![bfe!(0); RATE - r - 1]].concat();
            let write_padding = padding
                .chunks(5)
                .enumerate()
                .flat_map(|(i, chunk)| {
                    let pushes = chunk
                        .iter()
                        .rev()
                        .flat_map(|&w| triton_asm!(push { w }))
                        .collect::<Vec<_>>();
                    let address = buffer + bfe!((r + 5 * i) as u64);
                    triton_asm!({&pushes} push {address} write_mem {chunk.len()} pop 1)
                })
                .collect::<Vec<_>>();
            dispatch_leaves.extend(triton_asm!(
                {&ld(&v_t)} push {r} eq skiz call {open_label(r)}
            ));
            leaf_loops.extend(triton_asm!(
                {open_label(r)}:
                    {&write_padding}
                    call {leaf_label(r)}
                    return

                // _ dlen k s *fi *row n [root]
                {leaf_label(r)}:
                    dup 5 push 0 eq skiz return
                    sponge_init
                    dup 9 push 0 push 0 push 0 push 0 dup 11
                    call {label("absorb_k")}
                    {&last_chunk}
                    pop 1
                    // the node index of the leaf
                    dup 7 read_mem 1 addi {EXTENSION_DEGREE + 2} swap 9 pop 1
                    dup 11 add
                    push 1 swap 1
                    sponge_squeeze
                    pick 9 pick 9 pick 9 pick 9 pick 9 pop 5
                    // _ dlen k s *fi *row n [root] 1 node_index [digest]
                    call {label("traverse")}
                    pick 5 pop 1 pick 5 pop 1
                    assert_vector error_id {Self::WRONG_ROOT}
                    pick 6 dup 8 add place 6
                    pick 5 addi -1 place 5
                    recurse
            ));
        }

        // Authentication of the rows of columns of width up to
        // MAX_UNROLLED_LEAF_WIDTH, one loop per width: k = 3w div 10 chunks
        // from memory, then the last r = 3w mod 10 words and the padding of
        // `hash_varlen` from the stack.
        // _ dlen *fi *end *row [root] → _ dlen *fi' *end *end [root]
        let small_leaf_label = |w: usize| format!("{entrypoint}_leaf_w{w}");
        let mut dispatch_small_leaves = vec![];
        let mut small_leaf_loops = vec![];
        for w in 1..=MAX_UNROLLED_LEAF_WIDTH {
            let (k, r) = (3 * w / RATE, 3 * w % RATE);
            let full_chunks = if k == 0 {
                vec![]
            } else {
                let absorbs = vec![triton_asm!(sponge_absorb_mem); k].concat();
                triton_asm!(push 0 push 0 push 0 push 0 dup 9 {&absorbs} pop 5)
            };
            let padding = [
                vec![triton_asm!(push 0); RATE - r - 1].concat(),
                triton_asm!(push 1),
            ]
            .concat();
            let reads = (0..r)
                .collect::<Vec<_>>()
                .chunks(5)
                .map(|c| format!("read_mem {}", c.len()))
                .collect::<Vec<_>>()
                .join(" ");
            let last_chunk = if r == 0 {
                triton_asm!({&padding} sponge_absorb)
            } else {
                let reads = triton_asm!({ reads });
                triton_asm!(
                    {&padding}
                    dup {5 + RATE - r} addi {3 * w - 1} {&reads} pop 1
                    sponge_absorb
                )
            };
            dispatch_small_leaves.extend(triton_asm!(
                {&ld(&v_owidth)} push {w} eq skiz call {small_leaf_label(w)}
            ));
            small_leaf_loops.extend(triton_asm!(
                {small_leaf_label(w)}:
                    dup 5 dup 7 eq skiz return
                    sponge_init
                    {&full_chunks}
                    {&last_chunk}
                    // the node index of the leaf
                    dup 7 read_mem 1 addi {EXTENSION_DEGREE + 2} swap 9 pop 1
                    dup 9 add
                    push 1 swap 1
                    sponge_squeeze
                    pick 9 pick 9 pick 9 pick 9 pick 9 pop 5
                    call {label("traverse")}
                    pick 5 pop 1 pick 5 pop 1
                    assert_vector error_id {Self::WRONG_ROOT}
                    pick 5 addi {3 * w} place 5
                    recurse
            ));
        }

        // _ [acc] → _ [acc + Σ_g A_g[q]/(x - p_g)], for the query q at the
        // cursor
        let term_fast_body = triton_asm!(
            // _ [acc] x (3q + 2) *stop *rec
            {&ld(&v_mx)}
            {&ld(&v_cursor)} push 3 mul addi 2
            {&ld(&v_groups)} addi {-(group::SIZE as i64)}
            {&ld(&v_gend)} addi {-(group::SIZE as i64)}
            pick 6 pick 6 pick 6
            call {label("term_groups")}
            place 6 place 6 place 6 pop 4
        );

        let scalar_address =
            |i: usize| triton_asm!({&ld(&v_record)} addi {record::SCALARS + 3 * i});
        let deferring = triton_asm!(
            {self.term_scalars_label()}:
                {&st(&v_record)}
                push 0 push 0 push 0 push 0 push 0
                push 0 push 0 push 0 push 0 push 0 push 0 push 0
                {&scalar_address(scalar::PSI_TERM)}
                write_mem 5 write_mem 5 write_mem 2 pop 1
                push {self.flag} read_mem 1 pop 1
                skiz call {label("term_scalars_of_claim")}
                return

            {label("term_scalars_of_claim")}:
                {&ld(&v_fast)} assert error_id {Self::UNSUPPORTED_OBLIGATION}
                // g, the number of groups, and e
                {&ld(&v_gend)} {&ld(&v_groups)} push -1 mul add
                push {group::SIZE} swap 1 div_mod pop 1
                push {scalar::MAX_GROUPS + 1} dup 1 lt
                assert error_id {Self::UNSUPPORTED_OBLIGATION}
                push 4 mul
                {&ld(&v_term1)} {&ld(&v_fastg)} {&ld(&v_gb)} push 2 add mul add
                add
                {&ld(&v_record)} addi {record::KEY} read_mem 1 pop 1 add
                {&ld(&v_record)} addi {record::KEY} write_mem 1 pop 1
                {&ld(&v_fastg)} skiz call {label("term_scalar_psi")}
                {&ld(&v_groups)} {&scalar_address(scalar::MINUS_POINTS)}
                call {label("term_scalar_points")}
                pop 2
                return

            {label("term_scalar_psi")}:
                {&ld(&v_psid)} {&scalar_address(scalar::PSI_TERM)} write_mem 3 pop 1
                return

            // _ *rec *scalar
            {label("term_scalar_points")}:
                dup 1 {&ld(&v_gend)} eq skiz return
                dup 1 addi {group::MINUS_POINT + 2} read_mem 3 pop 1
                pick 3 write_mem 3
                pick 1 addi {group::SIZE} place 1
                recurse

            {self.term_regions_label()}:
                {&st(&v_record)}
                push {self.flag} read_mem 1 pop 1 push 0 eq skiz return
                {&ld(&v_groups)} call {label("term_region_loop")} pop 1
                return

            // _ *rec
            {label("term_region_loop")}:
                dup 0 {&ld(&v_gend)} eq skiz return
                dup 0 addi {group::ARRAY} read_mem 1 pop 1
                {&ld(&v_numq)} {&ld(&v_numq)} push 1 {&ld(&v_record)}
                call {append_region}
                addi {group::SIZE}
                recurse
        );

        let entry_points = triton_asm!(
            {&deferring}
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
                {&ld(&v_nround)} push 0 eq push 0 eq skiz call {label("rounds")}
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
                push 0 {&st(&v_j)}
                call {label("round_leaves_loop")}
                push 0 {&st(&v_c)}
                call {label("open_loop")}
                return

            // _ (-x) [deep_value] → _ (-x) [deep_value + Σ_b ξ^(b+1)·h_b(x)]
            {self.term_label()}:
                // _ (-x) [acc]
                dup 3 push -1 mul {&st(&v_mx)}
                {&ld(&v_fastg)} push 1 swap 1
                skiz call {label("term_fast_g")}
                skiz call {label("term_other")}
                {&ld(&v_cursor)} addi -1 {&st(&v_cursor)}
                return

            {label("term_other")}:
                {&ld(&v_term1)} push 1 swap 1
                skiz call {label("term_fast")}
                skiz call {label("term_slow")}
                return

            // _ (-x) [acc] 1 → _ (-x) [acc + G(ψ·x, e)·Σ_g A_g[q]/(x - p_g)] 0
            {label("term_fast_g")}:
                pop 1
                push 0 push 0 push 0
                {&term_fast_body}
                // G(t, e) = 1 + t·(1 + b·t), t = ψ·x
                {&ld(&v_psid)} {&ld(&v_mx)} xb_mul
                dup 2 dup 2 dup 2 {&ld(&v_gb)} xb_mul push 1 add
                xx_mul push 1 add
                xx_mul xx_add
                push 0
                return

            // _ (-x) [acc] → _ (-x) [acc + Σ_c term_c], column by column
            {label("term_slow")}:
                {&ld(&v_cursor)}
                {&ld(&v_page)} dup 0 {&ld(&v_ncols)} push {col::SIZE} mul add
                // _ (-x) [acc] (cursor+1) *col *end
                pick 5 pick 5 pick 5
                call {label("term_col_loop")}
                // _ (-x) (cursor+1) *end *end [acc']
                place 5 place 5 place 5 pop 3
                return

            // _ (-x) [acc] 1 → _ (-x) [acc + Σ_g A_g[q]/(x - p_g)] 0, group by
            // group, for the query q at the cursor
            {label("term_fast")}:
                pop 1
                {&term_fast_body}
                push 0
                return

            // _ x t *stop *rec [acc] → _ x t *stop *stop [acc'], t = 3q + 2
            {label("term_groups")}:
                dup 3 dup 5 eq skiz return
                dup 3 addi {group::MINUS_POINT + 2} read_mem 3 pop 1
                dup 9 add x_invert
                dup 6 addi {group::ARRAY} read_mem 1 pop 1
                dup 9 add read_mem 3 pop 1
                xx_mul xx_add
                pick 3 addi {-(group::SIZE as i64)} place 3
                recurse
        );

        let setup = triton_asm!(
            {label("setup")}:
                call {dyn_malloc} {&st(&v_page)}
                {&ld(&v_page)} addi {BUMP_OFFSET} {&st(&v_bump)}
                push 0 {&st(&v_ncols)}
                push 0 {&st(&v_ndirect)}
                push 0 {&st(&v_nround)}
                {&ld(&v_fri)} addi {ldt_domain_length} read_mem 1 pop 1 {&st(&v_dlen)}
                {&ld(&v_dlen)} log_2_floor {&st(&v_log2d)}
                {&ld(&v_fri)} addi {ldt_domain_offset} read_mem 1 pop 1 {&st(&v_doff)}
                {&ld(&v_dlen)} push {inverse_expansion} mul {&st(&v_dy)}
                {&ld(&v_fri)} addi {stir::param::NUM_FIRST_ROUND_QUERIES} read_mem 1 pop 1
                {&st(&v_t0)}
                push 0 {&st(&v_proof_len)}
                push 0 {&st(&v_tables)}
                return

            // The tables of the numbers of queries and of out-of-domain
            // points, which only the obligation rounds read.
            {label("write_tables")}:
                {&write_table(&self.num_queries_table(), &t_queries)}
                {&write_table(&self.num_ood_points_table(), &t_ood)}
                push 1 {&st(&v_tables)}
                return
        );

        // Load the fields of the obligation at v_p. Its encoding is that of
        // the values, the points, the width, d, log₂|L|, o and the root.
        let load_fields = triton_asm!(
            {&ld(&v_p)} addi 1 read_mem 1 pop 1 {&st(&v_nv)}
            {&ld(&v_p)} read_mem 1 pop 1 {&ld(&v_p)} add addi 1 {&st(&v_pp)}
            {&ld(&v_pp)} addi 1 read_mem 1 pop 1 {&st(&v_m)}
            {&ld(&v_pp)} read_mem 1 pop 1 {&ld(&v_pp)} add addi 1 {&st(&v_f)}
            {&ld(&v_f)} read_mem 1 pop 1 {&st(&v_width)}
            {&ld(&v_f)} addi 1 read_mem 1 pop 1 {&st(&v_d)}
            {&ld(&v_f)} addi 2 read_mem 1 pop 1 {&st(&v_log)}
            {&ld(&v_f)} addi 3 read_mem 1 pop 1 {&st(&v_o)}
        );

        // Pass 1: check every obligation and classify it, as `ObligationPlan::new`.
        let plan_code = triton_asm!(
            {label("plan")}:
                // the columns, below the plan, have room for this many
                push {MAX_NUM_OBLIGATIONS + 1} {&ld(&v_nobl)} lt assert error_id {unsupported}
                {&ld(&v_claim)} addi 2 {&st(&v_e)}
                push 0 {&st(&v_j)}
                call {label("plan_loop")}
                return

            {label("plan_loop")}:
                {&ld(&v_j)} {&ld(&v_nobl)} eq skiz return
                {&ld(&v_page)} addi {PLAN_OFFSET} {&ld(&v_j)} push {plan::SIZE} mul add {&st(&v_entry)}
                {&ld(&v_e)} addi 1 {&st(&v_p)}
                {&ld(&v_e)} read_mem 1 pop 1 addi 1 {&ld(&v_e)} add {&st(&v_e)}
                {&load_fields}

                // well formed: 1 ≤ log2|L| ≤ 31, o ≠ 0, d ≤ |L|/2, 1 ≤ m ≤ d - 2;
                // 1 ≤ m < d ≤ |L|/2 implies log2|L| ≥ 2, so the first bound
                // only keeps the exponent of |L|/2 from underflowing
                push {MAX_LOG2_DOMAIN_LENGTH + 1} {&ld(&v_log)} lt assert error_id {malformed}
                {&ld(&v_log)} push 0 lt assert error_id {malformed}
                {&ld(&v_o)} push 0 eq push 0 eq assert error_id {malformed}
                {&ld(&v_d)} {&ld(&v_log)} addi -1 push 2 pow lt push 0 eq assert error_id {malformed}
                {&ld(&v_m)} push 0 eq push 0 eq assert error_id {malformed}
                {&ld(&v_d)} {&ld(&v_m)} addi 1 lt assert error_id {malformed}

                // c ≥ 1 and c·m values
                {&ld(&v_width)} push 0 eq push 0 eq assert error_id {malformed}
                {&ld(&v_width)} {&ld(&v_nv)} div_mod
                push 0 eq assert error_id {malformed}
                {&ld(&v_m)} eq assert error_id {malformed}

                // no point in L: x^|L| ≠ o^|L|
                {&ld(&v_log)} addi -1 push 2 pow {&ld(&v_o)} pow dup 0 mul {&st(&v_ol)}
                {&ld(&v_m)} {&ld(&v_pp)} addi 2
                call {label("points_loop")}
                pop 2

                // direct: |L| = |D| and d - m ≤ d_y; relabeling puts it on D
                {&ld(&v_d)} {&ld(&v_m)} push -1 mul add {&st(&v_q)}
                {&ld(&v_log)} {&ld(&v_log2d)} eq
                {&ld(&v_q)} {&ld(&v_dy)} lt push 0 eq mul
                push 1 swap 1
                skiz call {label("plan_direct")}
                skiz call {label("plan_round")}

                // the entry
                {&ld(&v_p)} {&ld(&v_entry)} addi {plan::POINTER} write_mem 1 pop 1
                {&ld(&v_j)} addi 1 {&st(&v_j)}
                recurse

            // _ count *x → _ 0 *x_end, for the points x of the pairs. A
            // point outside the base field is not in L.
            {label("points_loop")}:
                dup 1 push 0 eq skiz return
                dup 0 {&read_xfe} pop 1
                push 0 eq swap 1 push 0 eq mul
                skiz call {label("base_field_point")}
                addi 3 swap 1 addi -1 swap 1
                recurse

            // _ count *x → _ count *x, for a point x in the base field
            {label("base_field_point")}:
                {&ld(&v_log)} addi -1 push 2 pow
                dup 1 {&read_xfe}
                call {xfe_pow}
                dup 2 dup 2 dup 2 xx_mul
                {&ld(&v_ol)} push -1 mul add
                {&xfe_nonzero} assert error_id {malformed}
                return

            {label("plan_direct")}:
                pop 1
                push 0 {&ld(&v_entry)} addi {plan::KIND} write_mem 1 pop 1
                {&ld(&v_ndirect)} addi 1 {&st(&v_ndirect)}
                push 0 push 0 call {label("fits")}
                push 0
                return

            // _ t s → _: the bound `obligation_proof_len` on the words of the
            // obligation's items is below MAX_OBLIGATION_ITEM_LEN, and the sum
            // of the bounds so far at most MAX_OBLIGATIONS_PROOF_LEN. All
            // values are below 2^46, so no arithmetic wraps.
            {label("fits")}:
                push 3 mul
                dup 1 {&ld(&v_t0)} add {&ld(&v_width)} mul push 3 mul add
                {&ld(&v_t0)} push 3 mul add
                swap 1 {&ld(&v_log)} mul
                {&ld(&v_t0)} {&ld(&v_log2d)} mul push 2 mul add addi 1
                push {Digest::LEN} mul add
                addi 36
                {&ld(&v_m)} push 9 mul add
                dup 0 split push {MAX_OBLIGATION_ITEM_LEN} swap 1 lt
                swap 1 push 0 eq mul assert error_id {unsupported}
                {&ld(&v_proof_len)} add dup 0 {&st(&v_proof_len)}
                split push {MAX_OBLIGATIONS_PROOF_LEN + 1} swap 1 lt
                swap 1 push 0 eq mul assert error_id {unsupported}
                return

            {label("plan_round")}:
                {&ld(&v_tables)} push 0 eq skiz call {label("write_tables")}
                // B = d - m
                {&ld(&v_q)} {&st(&v_b)}

                // B ≤ d_y
                {&ld(&v_b)} {&ld(&v_dy)} lt push 0 eq assert error_id {unsupported}

                // the numbers of queries and of out-of-domain points
                push {t_queries.write_address()}
                {&ld(&v_log)} {&ld(&v_b)} push 2 mul addi -1 log_2_floor push -1 mul add
                add read_mem 1 pop 1 {&st(&v_nq)}
                {&ld(&v_nq)} push {UNSUPPORTED} eq push 0 eq assert error_id {unsupported}
                push {t_ood.write_address()}
                {&ld(&v_b)} push 2 mul addi -1 log_2_floor
                dup 0 push {TABLE_WIDTH} mul
                {&ld(&v_log2d)} pick 2 push -1 mul add
                add add read_mem 1 pop 1 {&st(&v_nood)}
                {&ld(&v_nood)} push {UNSUPPORTED} eq push 0 eq assert error_id {unsupported}

                // the queries fit into L, and the points into B
                {&ld(&v_nq)} {&ld(&v_log)} push 2 pow lt push 0 eq assert error_id {unsupported}
                {&ld(&v_b)} {&ld(&v_nq)} {&ld(&v_nood)} add lt assert error_id {unsupported}

                {&ld(&v_nq)} {&ld(&v_nood)} call {label("fits")}

                push 1 {&ld(&v_entry)} addi {plan::KIND} write_mem 1 pop 1
                {&ld(&v_nround)} addi 1 {&st(&v_nround)}
                return
        );

        // Load the fields of the obligation of plan entry `v_entry`.
        let load_obligation = triton_asm!(
            {&ld(&v_entry)} addi {plan::POINTER} read_mem 1 pop 1 {&st(&v_p)}
            {&load_fields}
            {&ld(&v_d)} {&ld(&v_m)} push -1 mul add {&st(&v_q)}
            // relabeling: ρ = o_D/o if direct (kind 0), 1/o otherwise
            {&ld(&v_entry)} addi {plan::KIND} read_mem 1 pop 1
            push 1 {&ld(&v_doff)} push -1 mul add mul {&ld(&v_doff)} add
            {&ld(&v_o)} invert mul {&st(&v_rho)}
        );
        // _ → _, a new column at v_col
        let new_column = triton_asm!(
            {&ld(&v_page)} {&ld(&v_ncols)} push {col::SIZE} mul add {&st(&v_col)}
            {&ld(&v_ncols)} addi 1 {&st(&v_ncols)}
        );
        // Fill the column at v_col from the obligation at v_p, with κ, ψ and
        // the exponent on the stack, and τ at v_tau: _ [κ] [ψ] exp → _
        let fill_obligation_column = triton_asm!(
            {&col_field(col::EXP)} write_mem 1 pop 1
            {&col_field(col::PSI)} {&write_xfe}
            {&col_field(col::KAPPA)} {&write_xfe}
            {&ld(&v_m)} {&col_field(col::M)} write_mem 1 pop 1
            {&ld(&v_width)} {&col_field(col::WIDTH)} write_mem 1 pop 1
            {&ld(&v_tau)} {&col_field(col::TAU)} {&write_xfe}
            call {label("combined_pairs")}
            {&ld(&v_pairs)} {&col_field(col::PAIRS)} write_mem 1 pop 1
            {&ld(&v_pairs)} {&ld(&v_m)} call {label("weights")}
            {&col_field(col::WEIGHTS)} write_mem 1 pop 1
            {&ld(&v_f)} addi 8 read_mem 5 pop 1
            {&col_field(col::ROOT)} write_mem 5 pop 1
        );

        // Pass 2: the direct obligations.
        let direct = triton_asm!(
            {label("direct")}:
                push 3 call {sample_scalars}
                dup 0 addi 1 {&read_xfe} {&st(&v_theta)}
                dup 0 addi 4 {&read_xfe} {&st(&v_psi)}
                addi 7 {&read_xfe} {&st(&v_tau)}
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

        // Pass 3: one obligation round per obligation that is not direct.
        let rounds = triton_asm!(
            {label("rounds")}:
                push 0 {&st(&v_j)}
                call {label("round_loop")}
                return

            {label("round_loop")}:
                {&ld(&v_j)} {&ld(&v_nobl)} eq skiz return
                {&ld(&v_page)} addi {PLAN_OFFSET} {&ld(&v_j)} push {plan::SIZE} mul add {&st(&v_entry)}
                {&ld(&v_entry)} addi {plan::KIND} read_mem 1 pop 1
                skiz call {label("round")}
                {&ld(&v_j)} addi 1 {&st(&v_j)}
                recurse

            {label("round")}:
                {&load_obligation}
                {&ld(&v_q)} {&st(&v_b)}
                push {t_queries.write_address()}
                {&ld(&v_log)} {&ld(&v_b)} push 2 mul addi -1 log_2_floor push -1 mul add
                add read_mem 1 pop 1 {&st(&v_nq)}
                push {t_ood.write_address()}
                {&ld(&v_b)} push 2 mul addi -1 log_2_floor
                dup 0 push {TABLE_WIDTH} mul
                {&ld(&v_log2d)} pick 2 push -1 mul add
                add add read_mem 1 pop 1 {&st(&v_nood)}

                // τ; the root of g; the out-of-domain points and values
                push 1 call {sample_scalars} addi 1 {&read_xfe} {&st(&v_tau)}
                {&ld(&v_piter)} call {next_as_merkle_root} {&st(&v_groot)}
                {&ld(&v_nood)} call {sample_points} {&st(&v_oodp)}
                {&ld(&v_piter)} call {next_as_ood_values} {&st(&v_oodv)}
                {&ld(&v_oodv)} read_mem 1 pop 1 {&ld(&v_nood)} eq assert error_id {wrong_number}

                // the distinct queries, in order of first occurrence
                {&ld(&v_nq)} {&ld(&v_log)} push 2 pow call {sample_indices} {&st(&v_idx)}
                call {label("dedup")}

                // the member's rows at the queries, authenticated later
                {&ld(&v_piter)} call {next_as_values} {&st(&v_vals)}
                {&ld(&v_vals)} read_mem 1 pop 1 {&ld(&v_nu)} {&ld(&v_width)} mul eq
                assert error_id {wrong_number}
                {&ld(&v_piter)} call {next_as_auth} pop 1
                {&ld(&v_u)} {&ld(&v_entry)} addi {plan::QUERIES} write_mem 1 pop 1
                {&ld(&v_vals)} {&ld(&v_entry)} addi {plan::VALUES} write_mem 1 pop 1

                // the obligation's quotient, in the scratch column: κ = 1, no
                // degree correction
                push {scratch_col.write_address()} {&st(&v_col)}
                push 0 push 0 push 1
                push 0 push 0 push 0
                push 1
                {&fill_obligation_column}

                push 1 call {sample_scalars} addi 1 {&read_xfe} {&st(&v_psi)}

                // the pairs of g: out-of-domain points, then the queries
                {&ld(&v_nood)} {&ld(&v_nu)} add {&st(&v_s)}
                {&ld(&v_bump)} {&st(&v_gp)}
                {&ld(&v_bump)} {&ld(&v_s)} push 6 mul add {&st(&v_bump)}
                push 0 {&st(&v_n)}
                call {label("ood_pairs_loop")}

                push 32 {&ld(&v_log)} push -1 mul add push 2 pow push {root_of_unity_2_32} pow {&st(&v_omega)}
                {&ld(&v_tau)} {&st(&v_ctau)}
                push 0 {&st(&v_n)}
                call {label("query_loop")}

                // the column of g
                {&new_column}
                push 0 push 0 push 1 {&col_field(col::KAPPA)} {&write_xfe}
                {&ld(&v_psi)} {&col_field(col::PSI)} {&write_xfe}
                push 1 {&col_field(col::WIDTH)} write_mem 1 pop 1
                push 0 push 0 push 0 {&col_field(col::TAU)} {&write_xfe}
                {&ld(&v_dy)} {&ld(&v_b)} push -1 mul add {&ld(&v_s)} add addi 1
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

            // Per distinct query q: add the pair (x, f(x)) with x = ω^q, on L
            // relabeled to offset 1.
            {label("query_loop")}:
                {&ld(&v_n)} {&ld(&v_nu)} eq skiz return
                {&ld(&v_u)} {&ld(&v_n)} add addi 1 read_mem 1 pop 1 {&st(&v_r)}
                {&ld(&v_r)} {&ld(&v_omega)} pow {&st(&v_xi_pt)}
                push {scratch_col.write_address()} {&ld(&v_xi_pt)}
                {&ld(&v_vals)} addi 1 {&ld(&v_n)} {&ld(&v_width)} mul push 3 mul add
                {&ld(&v_width)}
                call {label("combine")}
                call {label("term")}
                {&ld(&v_gp)} {&ld(&v_nood)} {&ld(&v_n)} add push 6 mul add {&write_xfe}
                push 0 push 0 {&ld(&v_xi_pt)}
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
                push 0 {&st(&v_c)}
                call {label("prepare_loop")}
                push 1 {&st(&v_fast)}
                push 1 {&st(&v_same)}
                {&ld(&v_page)} addi {col::EXP} read_mem 1 pop 1 {&st(&v_e0)}
                push 0 {&st(&v_tot)}
                push 0 {&st(&v_c)}
                call {label("fast_loop")}
                // v_term1: every column has e = 1; v_fastg: every column is
                // direct, with the same e ∈ {2, 3}
                push {MAX_GROUPED_POINTS} {&ld(&v_tot)} lt
                dup 0 {&ld(&v_fast)} mul {&st(&v_term1)}
                {&ld(&v_e0)} push 2 eq {&ld(&v_e0)} push 3 eq add
                {&ld(&v_same)} mul mul {&st(&v_fastg)}
                {&ld(&v_term1)} {&ld(&v_fastg)} add {&st(&v_fast)}
                {&ld(&v_fastg)} skiz call {label("g_init")}
                {&ld(&v_fast)} skiz call {label("groups_build")}
                return

            // ψ of the direct columns, and b = 1 if e = 3
            {label("g_init")}:
                {&ld(&v_page)} addi {col::PSI} {&read_xfe} {&st(&v_psid)}
                {&ld(&v_e0)} push 3 eq {&st(&v_gb)}
                return

            // v_fast = 1 if every column has e = 1, and v_tot the number of
            // points of all columns
            {label("fast_loop")}:
                {&ld(&v_c)} {&ld(&v_ncols)} eq skiz return
                {&ld(&v_page)} {&ld(&v_c)} push {col::SIZE} mul add {&st(&v_col)}
                {&col_field(col::EXP)} read_mem 1 pop 1
                dup 0 push 1 eq {&ld(&v_fast)} mul {&st(&v_fast)}
                {&ld(&v_e0)} eq {&ld(&v_ndirect)} {&ld(&v_c)} lt mul
                {&ld(&v_same)} mul {&st(&v_same)}
                {&col_field(col::M)} read_mem 1 pop 1 {&ld(&v_tot)} add {&st(&v_tot)}
                {&ld(&v_c)} addi 1 {&st(&v_c)}
                recurse

            // The groups of equal points of all columns, with N_g = Σ n_i
            {label("groups_build")}:
                {&ld(&v_page)} addi {GROUP_OFFSET} {&st(&v_groups)}
                {&ld(&v_groups)} {&st(&v_gend)}
                push 0 {&st(&v_c)}
                call {label("groups_loop")}
                return

            {label("groups_loop")}:
                {&ld(&v_c)} {&ld(&v_ncols)} eq skiz return
                {&ld(&v_page)} {&ld(&v_c)} push {col::SIZE} mul add {&st(&v_col)}
                {&ld(&v_bump)} {&col_field(col::GROUPS)} write_mem 1 pop 1
                {&col_field(col::M)} read_mem 1 pop 1 {&st(&v_wm)}
                {&ld(&v_bump)} {&ld(&v_wm)} push 2 mul add {&st(&v_bump)}
                {&col_field(col::STRIDE)} read_mem 1 pop 1 addi 6 {&st(&v_wl)}
                push 0 {&st(&v_wi)}
                call {label("group_points")}
                {&ld(&v_c)} addi 1 {&st(&v_c)}
                recurse

            {label("group_points")}:
                {&ld(&v_wi)} {&ld(&v_wm)} eq skiz return
                {&col_field(col::TERMS)} read_mem 1 pop 1 {&ld(&v_wi)} {&ld(&v_wl)} mul add {&st(&v_wout)}
                {&ld(&v_groups)} call {label("find_group")}
                dup 0 {&ld(&v_gend)} eq
                dup 0 {&st(&v_new)}
                skiz call {label("new_group")}
                // N_g += n_i
                dup 0 addi {group::N + 2} read_mem 3 pop 1
                {&ld(&v_wout)} addi 3 {&read_xfe} xx_add
                dup 3 addi {group::N} {&write_xfe}
                // GROUPS[i] = (*rec, new)
                {&ld(&v_new)} swap 1
                {&col_field(col::GROUPS)} read_mem 1 pop 1 {&ld(&v_wi)} push 2 mul add
                write_mem 2 pop 1
                {&ld(&v_wi)} addi 1 {&st(&v_wi)}
                recurse

            // _ *rec → _ *rec', the record of the point -x_i at v_wout, or the
            // end of the records
            {label("find_group")}:
                dup 0 {&ld(&v_gend)} eq skiz return
                dup 0 addi {group::MINUS_POINT + 2} read_mem 3 pop 1
                {&ld(&v_wout)} {&read_xfe} {&neg_xfe} xx_add
                {&xfe_nonzero} push 0 eq skiz return
                addi {group::SIZE}
                recurse

            // _ *rec → _ *rec, a new record of the point at v_wout, N = 0
            {label("new_group")}:
                {&ld(&v_wout)} {&read_xfe} dup 3 addi {group::MINUS_POINT} {&write_xfe}
                push 0 push 0 push 0 dup 3 addi {group::N} {&write_xfe}
                {&ld(&v_gend)} addi {group::SIZE} {&st(&v_gend)}
                return

            // Per column, after the last challenge: the stride of its rows,
            // and for each point the words that `term_col_loop` reads.
            {label("prepare_loop")}:
                {&ld(&v_c)} {&ld(&v_ncols)} eq skiz return
                {&ld(&v_page)} {&ld(&v_c)} push {col::SIZE} mul add {&st(&v_col)}
                {&col_field(col::WIDTH)} read_mem 1 pop 1 push 3 mul
                {&col_field(col::STRIDE)} write_mem 1 pop 1
                {&ld(&v_bump)} {&col_field(col::TERMS)} write_mem 1 pop 1
                {&col_field(col::M)} read_mem 1 pop 1 {&st(&v_wm)}
                {&col_field(col::STRIDE)} read_mem 1 pop 1 addi 6 {&st(&v_wl)}
                {&ld(&v_bump)} {&ld(&v_wm)} {&ld(&v_wl)} mul add {&st(&v_bump)}
                push 0 {&st(&v_wi)}
                call {label("prepare_points")}
                {&ld(&v_c)} addi 1 {&st(&v_c)}
                recurse

            {label("prepare_points")}:
                {&ld(&v_wi)} {&ld(&v_wm)} eq skiz return
                // *out = TERMS + (6 + STRIDE)·i, *pair = PAIRS + 6i
                {&col_field(col::TERMS)} read_mem 1 pop 1 {&ld(&v_wi)} {&ld(&v_wl)} mul add {&st(&v_wout)}
                {&col_field(col::PAIRS)} read_mem 1 pop 1 {&ld(&v_wi)} push 6 mul add {&st(&v_wpairs)}
                // -x_i
                {&ld(&v_wpairs)} addi 3 {&read_xfe} {&neg_xfe}
                {&ld(&v_wout)} {&write_xfe}
                // κ·w_i
                {&col_field(col::WEIGHTS)} read_mem 1 pop 1 {&ld(&v_wi)} push 3 mul add {&read_xfe}
                {&col_field(col::KAPPA)} {&read_xfe} xx_mul
                // -κ·w_i·V_i
                dup 2 dup 2 dup 2
                {&ld(&v_wpairs)} {&read_xfe} xx_mul {&neg_xfe}
                {&ld(&v_wout)} addi 3 {&write_xfe}
                // κ·w_i·τ^l
                {&col_field(col::WIDTH)} read_mem 1 pop 1 {&ld(&v_wout)} addi 6
                call {label("prepare_coefficients")}
                pop 5
                {&ld(&v_wi)} addi 1 {&st(&v_wi)}
                recurse

            // _ [c] n *out → _ [c·τ^n] 0 *out', writing c·τ^l for l < n
            {label("prepare_coefficients")}:
                dup 1 push 0 eq skiz return
                dup 4 dup 4 dup 4 dup 3 {&write_xfe}
                pick 4 pick 4 pick 4 {&col_field(col::TAU)} {&read_xfe} xx_mul
                place 4 place 4 place 4
                addi 3 swap 1 addi -1 swap 1
                recurse

            {label("kappas_next")}:
                {&ld(&v_wpow)} {&ld(&v_xi)} xx_mul {&st(&v_wpow)}
                return

            {label("kappas_loop")}:
                {&ld(&v_c)} {&ld(&v_ncols)} eq skiz return
                {&ld(&v_page)} {&ld(&v_c)} push {col::SIZE} mul add {&st(&v_col)}
                {&ld(&v_ndirect)} {&ld(&v_c)} lt
                push 1 swap 1
                skiz call {label("kappa_direct")}
                skiz call {label("kappa_round")}
                {&ld(&v_c)} addi 1 {&st(&v_c)}
                recurse

            {label("kappa_direct")}:
                pop 1
                {&col_field(col::KAPPA)} {&read_xfe} {&ld(&v_xi)} xx_mul
                {&col_field(col::KAPPA)} {&write_xfe}
                push 0
                return

            {label("kappa_round")}:
                {&ld(&v_wpow)} {&col_field(col::KAPPA)} {&write_xfe}
                call {label("kappas_next")}
                return
        );

        let openings = triton_asm!(
            {label("open_loop")}:
                {&ld(&v_c)} {&ld(&v_ncols)} eq skiz return
                {&ld(&v_page)} {&ld(&v_c)} push {col::SIZE} mul add {&st(&v_col)}
                {&col_field(col::WIDTH)} read_mem 1 pop 1 {&st(&v_owidth)}
                {&ld(&v_piter)} call {next_as_values} {&st(&v_ovals)}
                {&ld(&v_ovals)} read_mem 1 pop 1 {&ld(&v_numq)} {&ld(&v_owidth)} mul eq
                assert error_id {wrong_number}
                {&ld(&v_piter)} call {next_as_auth} pop 1
                {&ld(&v_ovals)} addi 1 {&col_field(col::OPENED)} write_mem 1 pop 1
                push {MAX_UNROLLED_LEAF_WIDTH + 1} {&ld(&v_owidth)} lt
                push 1 swap 1
                skiz call {label("open_small")}
                skiz call {label("open_generic")}
                {&ld(&v_fast)} skiz call {label("dot_column")}
                {&ld(&v_c)} addi 1 {&st(&v_c)}
                recurse

            {label("open_small")}:
                pop 1
                // _ dlen *fi *end *row [root]
                {&ld(&v_dlen)}
                {&ld(&v_frev)} addi {EXTENSION_DEGREE + 1}
                {&ld(&v_ovals)} addi 1 {&ld(&v_numq)} {&ld(&v_owidth)} push 3 mul mul add
                {&ld(&v_ovals)} addi 1
                {&col_field(col::ROOT)} addi 4 read_mem 5 pop 1
                {&dispatch_small_leaves}
                pop 5 pop 4
                push 0
                return

            {label("open_generic")}:
                // _ dlen k s *fi *row n [root], s = 3·width = 10·k + r
                {&ld(&v_dlen)}
                {&ld(&v_owidth)} push 3 mul push {RATE} dup 1 div_mod {&st(&v_t)}
                swap 1
                {&ld(&v_frev)} addi {EXTENSION_DEGREE + 1}
                {&ld(&v_ovals)} addi 1
                {&ld(&v_numq)}
                {&col_field(col::ROOT)} addi 4 read_mem 5 pop 1
                {&dispatch_leaves}
                pop 5 pop 5 pop 1
                return

            // The leaves that the rounds read, for each obligation with a round.
            {label("round_leaves_loop")}:
                {&ld(&v_j)} {&ld(&v_nobl)} eq skiz return
                {&ld(&v_page)} addi {PLAN_OFFSET} {&ld(&v_j)} push {plan::SIZE} mul add {&st(&v_entry)}
                {&ld(&v_entry)} addi {plan::KIND} read_mem 1 pop 1
                skiz call {label("round_leaves")}
                {&ld(&v_j)} addi 1 {&st(&v_j)}
                recurse

            {label("round_leaves")}:
                {&load_obligation}
                {&ld(&v_f)} addi 4 {&st(&v_mroot)}
                {&ld(&v_entry)} addi {plan::QUERIES} read_mem 1 pop 1 {&st(&v_u)}
                {&ld(&v_entry)} addi {plan::VALUES} read_mem 1 pop 1 {&st(&v_vals)}
                {&ld(&v_u)} read_mem 1 pop 1 {&st(&v_nu)}
                push 0 {&st(&v_n)}
                call {label("round_leaf_loop")}
                return

            {label("round_leaf_loop")}:
                {&ld(&v_n)} {&ld(&v_nu)} eq skiz return
                push 1 {&ld(&v_log)} push 2 pow
                {&ld(&v_u)} {&ld(&v_n)} add addi 1 read_mem 1 pop 1 add
                {&ld(&v_vals)} addi 1 {&ld(&v_n)} {&ld(&v_width)} mul push 3 mul add
                {&ld(&v_width)} push 3 mul
                call {label("verify_leaf")}
                {&ld(&v_n)} addi 1 {&st(&v_n)}
                recurse


            // _ k *col *end [acc] → _ k *end *end [acc + Σ_c term_c], with
            // k = cursor, so that the row of the current query starts at
            // OPENED + k·STRIDE
            {label("term_col_loop")}:
                dup 4 dup 4 eq skiz return
                // the stride s and the row r0 = OPENED + k·s of the query
                dup 4 addi {col::STRIDE} read_mem 1 pop 1
                dup 5 addi {col::OPENED} read_mem 1 pop 1
                dup 1 dup 8 mul add
                dup 6 addi {col::M} read_mem 1 pop 1
                dup 7 addi {col::TERMS} read_mem 1 pop 1
                push 0 push 0 push 0
                // _ k *col *end [acc] s r0 m *t [S]
                call {label("term_points")}
                // _ k *col *end [acc] s r0 0 *t [S]
                pick 3 pop 1 pick 3 pop 1 pick 3 pop 1 pick 3 pop 1
                // _ k *col *end [acc] [S]
                dup 7 addi {col::EXP} read_mem 1 pop 1 push 1 eq
                push 0 eq skiz call {label("term_degcor")}
                xx_add
                pick 4 addi {col::SIZE} place 4
                recurse

            // _ s r0 m *t [S] → _ s r0 0 *t' [S + Σ_i (Σ_l c_{i,l}·u_l + nb_i)/(x - x_i)]
            // for the row u at r0 with s words and the m points at *t
            {label("term_points")}:
                dup 4 push 0 eq skiz return
                dup 3 addi 2 read_mem 3 pop 1
                {&ld(&v_mx)} add
                x_invert
                // _ s r0 m *t [S] [1/(x - x_i)]
                dup 9 dup 9 add
                dup 7 addi 5 read_mem 3 pop 1
                dup 10 addi 6
                dup 13
                // _ s r0 m *t [S] [inv] r_end [nb_i] *c *u
                call {label("dot_loop")}
                pop 1 swap 11 pop 1 pick 3 pop 1
                // _ s r0 m *t' [S] [inv] [dot]
                xx_mul xx_add
                pick 4 addi -1 place 4
                recurse

            // _ r_end [acc] *c *u → _ r_end [acc + Σ c·u] *c' r_end
            {label("dot_loop")}:
                xx_dot_step
                dup 0 dup 6 eq skiz return
                recurse

            // _ k *col *end [acc] [S] → _ k *col *end [acc] [S·G(ψ·x, e)]
            {label("term_degcor")}:
                dup 7 {&st(&v_tcol)}
                {&ld(&v_tcol)} addi {col::PSI} {&read_xfe} {&ld(&v_mx)} xb_mul
                dup 2 dup 2 dup 2 push -1 add
                push 0 eq swap 1 push 0 eq mul swap 1 push 0 eq mul
                push 1 swap 1
                skiz call {label("geometric_one")}
                skiz call {label("geometric")}
                xx_mul
                return

        );

        let subroutines = triton_asm!(
            // _ 1 node_index *row num_words → _, against the root at *v_mroot
            {label("verify_leaf")}:
                call {hash_varlen}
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

            // _ *row c → _ [Σ_l τ^l·row_l], with τ at v_ctau: Horner's rule
            // from the last entry
            {label("combine")}:
                swap 1 dup 1 addi -1 push 3 mul add
                push 0 push 0 push 0
                call {label("combine_loop")}
                pick 4 pop 1 pick 3 pop 1
                return

            // _ count *entry [acc] → _ 0 *entry' [acc']
            {label("combine_loop")}:
                dup 4 push 0 eq skiz return
                {&ld(&v_ctau)} xx_mul
                dup 3 {&read_xfe} xx_add
                pick 3 addi -3 place 3
                pick 4 addi -1 place 4
                recurse

            // The pairs (V_i, x_i) of the obligation at v_p, with τ at v_tau,
            // in a new array at v_pairs.
            {label("combined_pairs")}:
                {&ld(&v_tau)} {&st(&v_ctau)}
                {&ld(&v_bump)} {&st(&v_pairs)}
                {&ld(&v_bump)} {&ld(&v_m)} push 6 mul add {&st(&v_bump)}
                push 0 {&st(&v_pi)}
                call {label("combined_pairs_loop")}
                return

            {label("combined_pairs_loop")}:
                {&ld(&v_pi)} {&ld(&v_m)} eq skiz return
                {&ld(&v_p)} addi 2 {&ld(&v_pi)} {&ld(&v_width)} mul push 3 mul add
                {&ld(&v_width)}
                call {label("combine")}
                {&ld(&v_pairs)} {&ld(&v_pi)} push 6 mul add {&write_xfe}
                {&ld(&v_pp)} addi 2 {&ld(&v_pi)} push 3 mul add {&read_xfe}
                {&ld(&v_rho)} xb_mul
                {&ld(&v_pairs)} {&ld(&v_pi)} push 6 mul add addi 3 {&write_xfe}
                {&ld(&v_pi)} addi 1 {&st(&v_pi)}
                recurse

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
                // the points are distinct (well formed)
                dup 2 dup 2 dup 2 {&xfe_nonzero} assert error_id {malformed}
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

        // The dot products of the opened rows of a column, for the grouped
        // points: for each point x_i of the column, A_g[q] += Σ_l c_{i,l}·u_{q,l}
        // for every query q, where g is the group of x_i. The column that
        // created the group starts from N_g instead of A_g[q].
        let dot_label = |w: usize, first: bool| format!("{entrypoint}_dot_{w}_{}", first as u8);
        let variant = |w: usize, first: bool| (first as usize) * 64 + w;
        let mut dot_loops = vec![];
        let mut dispatch_dots = vec![];
        for first in [false, true] {
            for w in 0..=MAX_UNROLLED_WIDTH {
                dispatch_dots.extend(triton_asm!(
                    {&ld(&v_var)} push {variant(w, first)} eq skiz call {dot_label(w, first)}
                ));
                // _ end c0 Aq row → _ end c0 Aq' end
                let body = if w == 0 {
                    let load = if first {
                        ld(&v_gn)
                    } else {
                        triton_asm!(dup 2 addi 2 read_mem 3 pop 1)
                    };
                    triton_asm!(
                        dup 0 {&ld(&v_os)} add
                        {&load}
                        // _ end c0 Aq row r_end [acc] *c *u
                        dup 6 dup 5
                        call {label("dot_loop")}
                        pop 2
                        dup 5 write_mem 3
                        swap 3 pop 1 swap 1 pop 1
                    )
                } else {
                    let load = if first {
                        ld(&v_gn)
                    } else {
                        triton_asm!(dup 1 addi 2 read_mem 3 pop 1)
                    };
                    let steps = vec![triton_asm!(xx_dot_step); w].concat();
                    triton_asm!(
                        {&load}
                        // _ end c0 Aq row [acc] *c *u
                        dup 5 dup 4
                        {&steps}
                        swap 5 pop 2
                        dup 4 write_mem 3
                        swap 2 pop 1
                    )
                };
                dot_loops.extend(triton_asm!(
                    {dot_label(w, first)}:
                        dup 0 dup 4 eq skiz return
                        {&body}
                        recurse
                ));
            }
        }
        let dots = triton_asm!(
            {label("dot_column")}:
                {&col_field(col::STRIDE)} read_mem 1 pop 1 {&st(&v_os)}
                {&col_field(col::STRIDE)} read_mem 1 pop 1 addi 6 {&st(&v_wl)}
                {&col_field(col::M)} read_mem 1 pop 1 {&st(&v_wm)}
                push 0 {&st(&v_wi)}
                call {label("dot_points")}
                return

            {label("dot_points")}:
                {&ld(&v_wi)} {&ld(&v_wm)} eq skiz return
                {&col_field(col::GROUPS)} read_mem 1 pop 1 {&ld(&v_wi)} push 2 mul add
                addi 1 read_mem 2 pop 1
                // _ new *rec
                {&st(&v_grec)}
                dup 0 {&st(&v_new)}
                skiz call {label("dot_alloc")}
                {&col_field(col::TERMS)} read_mem 1 pop 1 {&ld(&v_wi)} {&ld(&v_wl)} mul add addi 6
                {&st(&v_c0)}
                // the variant: unrolled for widths up to MAX_UNROLLED_WIDTH
                {&col_field(col::WIDTH)} read_mem 1 pop 1
                dup 0 push {MAX_UNROLLED_WIDTH + 1} swap 1 lt
                mul
                {&ld(&v_new)} push 64 mul add {&st(&v_var)}
                // _ end c0 Aq row
                {&ld(&v_ovals)} addi 1 {&ld(&v_numq)} {&ld(&v_os)} mul add
                {&ld(&v_c0)}
                {&ld(&v_grec)} addi {group::ARRAY} read_mem 1 pop 1
                {&ld(&v_ovals)} addi 1
                {&dispatch_dots}
                pop 4
                {&ld(&v_wi)} addi 1 {&st(&v_wi)}
                recurse

            // The array of the group at v_grec, and N_g at v_n
            {label("dot_alloc")}:
                {&ld(&v_bump)} {&ld(&v_grec)} addi {group::ARRAY} write_mem 1 pop 1
                {&ld(&v_bump)} {&ld(&v_numq)} push 3 mul add {&st(&v_bump)}
                {&ld(&v_grec)} addi {group::N} {&read_xfe} {&st(&v_gn)}
                return
        );

        [
            entry_points,
            setup,
            plan_code,
            direct,
            rounds,
            kappas,
            openings,
            subroutines,
            leaf_loops,
            small_leaf_loops,
            dot_loops,
            dots,
        ]
        .concat()
    }
}

#[cfg(test)]
mod tests {
    use triton_vm::error::VerificationError;
    use triton_vm::isa::error::InstructionError;
    use triton_vm::low_degree_test::LowDegreeTest;
    use triton_vm::obligation::Obligation;
    use triton_vm::proof_stream::ProofStream;
    use twenty_first::util_types::sponge::Sponge;

    use super::*;
    use crate::empty_stack;
    use crate::test_prelude::test;

    /// The error ID of the plan of the tasm verifier and the error of the Rust
    /// plan, as an error ID, for a claim with `obligations`.
    fn plan_errors(obligations: &[Obligation]) -> (Option<i128>, Option<i128>) {
        let stark = Stark::default();
        let stir = stir::stir_for(&stark, 10);
        let rust = match stark.verify_obligation_rounds(obligations, &mut ProofStream::new(), &stir)
        {
            Err(VerificationError::MalformedObligation(_)) => Some(710),
            Err(VerificationError::UnsupportedObligation(_)) => Some(711),
            _ => None,
        };

        let snippet = ObligationRounds {
            stark,
            flag: bfe!(1_u64 << 40),
        };
        let mut library = Library::new();
        let entrypoint = library.import(Box::new(snippet));
        // the claim lies outside the pages of `DynMalloc`, as in the verifier
        let (claim, params) = (bfe!(1_u64 << 63), bfe!(1_u64 << 31));
        let code = triton_asm!(
            push {claim} call {snippet.store_claim_label()}
            push 0 push {params} call {entrypoint}
            halt
            {&library.all_imports()}
        );
        let mut ram = std::collections::HashMap::new();
        let encoding = obligations.to_vec().encode();
        let field = [vec![bfe!(encoding.len() as u64)], encoding].concat();
        for (i, &word) in field.iter().enumerate() {
            ram.insert(claim + bfe!(i as u64), word);
        }
        let domain = stir.initial_domain();
        ram.insert(
            params + bfe!(stir::param::DOMAIN_LENGTH as u64),
            bfe!(domain.len() as u64),
        );
        ram.insert(
            params + bfe!(stir::param::DOMAIN_OFFSET as u64),
            domain.offset(),
        );
        let t0 = bfe!(stir.num_first_round_queries() as u64);
        ram.insert(
            params + bfe!(stir::param::NUM_FIRST_ROUND_QUERIES as u64),
            t0,
        );
        let mut vm_state = VMState::new(
            Program::new(&code),
            PublicInput::default(),
            NonDeterminism::default().with_ram(ram),
        );
        vm_state.op_stack.stack = empty_stack();
        vm_state.sponge = Some(Tip5::init());
        let tasm = match vm_state.run() {
            Err(InstructionError::AssertionFailed(assertion)) => assertion.id,
            _ => None,
        };
        (tasm, rust)
    }

    #[macro_rules_attr::apply(test)]
    fn plans_reject_the_same_claims_with_the_same_errors() {
        let stark = Stark::default();
        let degree_bound = stark.ldt_degree_bound(&stir::stir_for(&stark, 10));
        let base = Obligation {
            root: Digest::default(),
            domain_offset: bfe!(1),
            log2_domain_length: 12,
            degree_bound: 300,
            width: 2,
            points: vec![xfe!([3, 1, 4])],
            values: vec![xfe!(1), xfe!(5)],
        };
        let constants = Obligation {
            degree_bound: 2,
            ..base.clone()
        };
        let too_high = Obligation {
            log2_domain_length: 20,
            degree_bound: degree_bound as u32 + 2,
            ..base.clone()
        };
        let zero_width = Obligation {
            width: 0,
            values: vec![],
            ..base.clone()
        };
        let point_in_domain = Obligation {
            points: vec![xfe!(1)],
            ..base.clone()
        };
        // direct, with a point twice: found where the weights are computed
        let log2_ldt_len = stir::stir_for(&stark, 10).initial_domain().len().ilog2();
        let repeated_point = Obligation {
            log2_domain_length: log2_ldt_len,
            points: vec![xfe!([3, 1, 4]); 2],
            values: vec![xfe!(1); 4],
            ..base.clone()
        };
        // an item of the rows would exceed MAX_OBLIGATION_ITEM_LEN words
        let wide = Obligation {
            width: 1 << 15,
            values: vec![xfe!(1); 1 << 15],
            ..base.clone()
        };
        let cases = [
            (vec![constants.clone()], 710),
            (vec![zero_width], 710),
            (vec![point_in_domain], 710),
            (vec![repeated_point], 710),
            (vec![wide], 711),
            (vec![base.clone(); 4000], 711),
            (vec![too_high.clone()], 711),
            (vec![too_high, constants], 711),
            (vec![base; MAX_NUM_OBLIGATIONS + 1], 711),
        ];
        for (obligations, error_id) in cases {
            assert_eq!((Some(error_id), Some(error_id)), plan_errors(&obligations));
        }
    }
}
