//! The [STIR](Stir) low-degree test, verified in Triton assembly.
//!
//! [`DeriveStirFromStark`] puts the STIR parameters for a given padded height
//! into memory, and [`StirVerify`] verifies a STIR proof. Together they accept
//! the proofs that [`Stir::verify`] accepts. The snippet reads authentication
//! paths from the non-deterministic digests, in the order produced by
//! [`extract_nondeterministic_digests`], and polynomials that it checks at a
//! random point from the secret input, as produced by
//! [`nondeterministic_tokens`]. With honest non-determinism, the snippet
//! accepts every proof that [`Stir::verify`] accepts, except with probability
//! at most n/|F_ext| per full round, n being the size of the quotient set. It
//! accepts a proof that [`Stir::verify`] rejects with probability at most
//! 2n/|F_ext| per evaluation of Tip5 that the prover spends.

use std::collections::HashMap;

use itertools::Itertools;
use triton_vm::low_degree_test::LowDegreeTest;
use triton_vm::low_degree_test::stir::Postscript;
use triton_vm::low_degree_test::stir::Stir;
use triton_vm::low_degree_test::stir::StirResponse;
use triton_vm::prelude::*;
use triton_vm::proof_item::ProofItem;
use triton_vm::proof_item::ProofItemVariant;
use triton_vm::proof_stream::ProofStream;
use triton_vm::stark::LdtChoice;
use twenty_first::math::polynomial::Polynomial;
use twenty_first::prelude::MerkleTreeInclusionProof;

use crate::arithmetic::xfe::mod_pow_u32::XfeModPowU32;
use crate::field;
use crate::hashing::algebraic_hasher::sample_indices::SampleIndices;
use crate::hashing::algebraic_hasher::sample_scalar_one::SampleScalarOne;
use crate::hashing::algebraic_hasher::sample_scalars::SampleScalars;
use crate::hashing::merkle_verify::MerkleVerify;
use crate::library::StaticAllocation;
use crate::memory::dyn_malloc::DynMalloc;
use crate::prelude::*;
use crate::verifier::vm_proof_iter::dequeue_next_as::DequeueNextAs;

/// The smallest log₂ of the padded height that the verifier accepts.
pub const MIN_LOG2_PADDED_HEIGHT: u32 = 8;

/// The largest log₂ of the padded height that the verifier accepts. Equals
/// `triton_vm::stark::MAX_LOG2_PADDED_HEIGHT`, which is not public.
pub const MAX_LOG2_PADDED_HEIGHT: u32 = 28;

/// The folding factor the snippet is written for.
const FOLDING_FACTOR: usize = 4;

/// Word offsets into the parameters that [`DeriveStirFromStark`] writes.
pub mod param {
    pub const DOMAIN_LENGTH: usize = 0;
    pub const DOMAIN_OFFSET: usize = 1;
    pub const DOMAIN_GENERATOR: usize = 2;
    pub const NUM_FIRST_ROUND_QUERIES: usize = 3;
    pub const FINAL_NUM_QUERIES: usize = 4;
    pub const FINAL_DEGREE: usize = 5;
    pub const NUM_ROUNDS: usize = 6;
    /// Followed by one pair `(in-domain queries, out-of-domain queries)` per
    /// full round.
    pub const ROUNDS: usize = 7;
}

/// The parameters of `stir`, as [`DeriveStirFromStark`] writes them to memory.
pub fn parameter_words(stir: &Stir) -> Vec<BFieldElement> {
    assert_eq!(FOLDING_FACTOR, stir.folding_factor());
    let domain = stir.initial_domain();
    let mut words = vec![
        bfe!(domain.len() as u64),
        domain.offset(),
        domain.generator(),
        bfe!(stir.num_first_round_queries() as u64),
        bfe!(stir.final_num_in_domain_queries() as u64),
        bfe!(stir.final_degree() as u64),
        bfe!(stir.round_queries().len() as u64),
    ];
    for (in_domain, out_of_domain) in stir.round_queries() {
        words.push(bfe!(in_domain as u64));
        words.push(bfe!(out_of_domain as u64));
    }
    words
}

/// The STIR instance that `stark` uses for the given log₂ of the padded
/// height.
///
/// # Panics
///
/// Panics if `stark` does not always use STIR.
pub fn stir_for(stark: &Stark, log2_padded_height: u32) -> Stir {
    assert_eq!(
        Some(LdtChoice::Stir),
        stark.ldt_choice,
        "the tasm verifier supports STIR only"
    );
    stark.stir(1 << log2_padded_height).unwrap()
}

/// The digests that [`StirVerify`] reads from the non-deterministic digests
/// when verifying the STIR proof at the front of `proof_stream`, in order.
///
/// Returns them together with the verifier's postscript, and advances
/// `proof_stream` past the STIR proof.
///
/// # Panics
///
/// Panics if the proof does not verify.
pub fn extract_nondeterministic_digests(
    stir: &Stir,
    proof_stream: &mut ProofStream,
) -> (Vec<Digest>, Postscript) {
    let first_item = proof_stream.items_index;
    let postscript = stir.verify(proof_stream).unwrap();
    let triton_vm::low_degree_test::VerifierPostscript::Stir(postscript) = postscript else {
        unreachable!()
    };
    let responses = proof_stream.items[first_item..proof_stream.items_index]
        .iter()
        .filter_map(|item| match item {
            ProofItem::StirResponse(response) => Some(response.clone()),
            _ => None,
        });

    let rounds = postscript
        .rounds
        .iter()
        .map(|r| (r.domain, r.folded_queried_indices().collect::<Vec<_>>()))
        .chain(std::iter::once((
            postscript.final_round.domain,
            postscript.final_round.folded_queried_indices().collect(),
        )));

    let mut digests = vec![];
    for ((domain, folded_indices), response) in rounds.zip_eq(responses) {
        let StirResponse {
            queried_leafs,
            auth_structure,
        } = response;
        let leaf_digests = queried_leafs
            .iter()
            .map(|leaf| Tip5::hash_varlen(&leaf.iter().flat_map(|x| x.coefficients).collect_vec()));
        let tree_height = (domain.len() / FOLDING_FACTOR).ilog2();
        let paths = MerkleTreeInclusionProof {
            tree_height,
            indexed_leafs: folded_indices.into_iter().zip(leaf_digests).collect(),
            authentication_structure: auth_structure,
        }
        .into_authentication_paths()
        .unwrap();
        digests.extend(paths.concat());
    }

    (digests, postscript)
}

/// The words that [`StirVerify`] reads from the secret input, given the
/// postscript of [`Stir::verify`].
///
/// Per round, first: the distinct folded indices of the queried leaves, in
/// order of first occurrence.
///
/// Per full round, with p_i and a_i the points and answers of the quotient set
/// of size n: the coefficients of Z = ∏(X - p_i) except the leading 1, the n
/// coefficients of the interpolant A of the answers, and the n-1 coefficients
/// of H = Σ (A - a_i)/(X - p_i).
///
/// Per round after a full round, before the words above: for each distinct
/// queried leaf, in the order of first occurrence, and for each of its 4 points
/// w, the values A(w) and Z(w) of the previous round's A and Z; then the n
/// coefficients of H_A = Σ (A - A(w))/(X - w) and of H_Z = Σ (Z - Z(w))/(X - w).
///
/// For the final round, with p_i the distinct queried points and P the final
/// polynomial: the coefficients of Σ (P - P(p_i))/(X - p_i), as many as P has.
///
/// Each group of words is padded with zeros to a multiple of 5, and every 5
/// words are reversed, the order in which `divine 5` and `write_mem 5` put them
/// into memory.
pub fn nondeterministic_tokens(postscript: &Postscript) -> Vec<BFieldElement> {
    let mut tokens = vec![];
    let mut previous: Option<(Vec<XFieldElement>, Vec<XFieldElement>)> = None;
    for round in &postscript.rounds {
        tokens.extend(distinct_indices(round.folded_queried_indices()));
        if let Some((zerofier, interpolant)) = &previous {
            tokens.extend(claims(
                zerofier,
                interpolant,
                round.domain,
                round.folded_queried_indices(),
            ));
        }
        let points = &round.quotient_set;
        let n = points.len();
        let padded = |polynomial: Polynomial<XFieldElement>, len| {
            let mut coefficients = polynomial.coefficients().to_vec();
            coefficients.resize(len, xfe!(0));
            coefficients
        };
        let zerofier = padded(Polynomial::zerofier(points), n + 1);
        let interpolant = padded(Polynomial::interpolate(points, &round.quotient_answers), n);
        let h = sum_of_quotients(&interpolant, points);
        tokens.extend(chunked_words(
            &[&zerofier[..n], &interpolant, &h[..n - 1]].concat(),
        ));
        previous = Some((zerofier, interpolant));
    }

    let final_round = &postscript.final_round;
    let domain = final_round.domain;
    tokens.extend(distinct_indices(final_round.folded_queried_indices()));
    if let Some((zerofier, interpolant)) = &previous {
        tokens.extend(claims(
            zerofier,
            interpolant,
            domain,
            final_round.folded_queried_indices(),
        ));
    }
    let points = final_round
        .folded_queried_indices()
        .unique()
        .map(|f| {
            (domain.offset() * domain.generator().mod_pow(f as u64))
                .mod_pow(4)
                .lift()
        })
        .collect_vec();
    let polynomial = final_round.polynomial.coefficients();
    tokens.extend(chunked_words(&sum_of_quotients(polynomial, &points)));
    tokens
}

/// The claimed values of A and Z at the points of the queried leaves of a
/// round with the given domain, and the polynomials H_A and H_Z that check
/// them. See [`nondeterministic_tokens`].
fn claims(
    zerofier: &[XFieldElement],
    interpolant: &[XFieldElement],
    domain: triton_vm::arithmetic_domain::ArithmeticDomain,
    folded_indices: impl Iterator<Item = usize>,
) -> Vec<BFieldElement> {
    let n = interpolant.len();
    let omega = domain
        .generator()
        .mod_pow((domain.len() / FOLDING_FACTOR) as u64);
    let points = folded_indices
        .unique()
        .flat_map(|f| {
            let x = domain.offset() * domain.generator().mod_pow(f as u64);
            (0..FOLDING_FACTOR as u64).map(move |j| x * omega.mod_pow(j))
        })
        .collect_vec();
    let z = Polynomial::new(zerofier.to_vec());
    let a = Polynomial::new(interpolant.to_vec());
    let values = points
        .iter()
        .flat_map(|&w| [a.evaluate::<_, XFieldElement>(w), z.evaluate(w)])
        .collect_vec();
    let points = points.into_iter().map(|w| w.lift()).collect_vec();
    let h_a = sum_of_quotients(interpolant, &points);
    let h_z = sum_of_quotients(zerofier, &points);
    [
        chunked_words(&values),
        chunked_words(&[&h_a[..n], &h_z[..n]].concat()),
    ]
    .concat()
}

/// The coefficients of Σ (P - P(p_i))/(X - p_i), as many as P has.
fn sum_of_quotients(
    coefficients: &[XFieldElement],
    points: &[XFieldElement],
) -> Vec<XFieldElement> {
    let n = coefficients.len();
    let mut sum = vec![xfe!(0); n];
    for &p in points {
        // synthetic division
        let mut quotient_coefficient = xfe!(0);
        for k in (1..n).rev() {
            quotient_coefficient = coefficients[k] + p * quotient_coefficient;
            sum[k - 1] += quotient_coefficient;
        }
    }
    sum
}

/// The words of memory that [`StirVerify`] reads at `*proof_hints`: per round,
/// with folded length L, the position k of every distinct folded index f, in
/// order of first occurrence, at offset `L + f`. Since the folded lengths of
/// the rounds are distinct powers of 2, the rounds use disjoint parts of a
/// region of 2·L_0 words, with L_0 the folded length of the first round. Only
/// the queried offsets are set.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ProofHints {
    len: u64,
    words: HashMap<u64, BFieldElement>,
}

impl ProofHints {
    /// The hints for the given postscript of [`Stir::verify`].
    pub fn new(postscript: &Postscript) -> Self {
        let queried = postscript
            .rounds
            .iter()
            .map(|round| (round.domain, round.folded_queried_indices().collect_vec()))
            .chain([(
                postscript.final_round.domain,
                postscript
                    .final_round
                    .folded_queried_indices()
                    .collect_vec(),
            )])
            .collect_vec();
        let len = 2 * (queried[0].0.len() / FOLDING_FACTOR) as u64;
        let mut words = HashMap::new();
        for (domain, indices) in queried {
            let map = (domain.len() / FOLDING_FACTOR) as u64;
            for (k, f) in indices.into_iter().unique().enumerate() {
                words.insert(map + f as u64, bfe!(k as u64));
            }
        }
        Self { len, words }
    }

    /// The number of words of the region, set or not.
    pub fn len(&self) -> u64 {
        self.len
    }

    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// Write the hints to memory at `address`, and return the first address
    /// after the region. The region must lie in page 0, which [`StirVerify`]
    /// checks.
    pub fn write_to_memory(
        &self,
        memory: &mut HashMap<BFieldElement, BFieldElement>,
        address: BFieldElement,
    ) -> BFieldElement {
        for (&offset, &word) in &self.words {
            memory.insert(address + bfe!(offset), word);
        }
        address + bfe!(self.len)
    }
}

/// The distinct folded indices, in order of first occurrence.
fn distinct_indices(folded_indices: impl Iterator<Item = usize>) -> Vec<BFieldElement> {
    chunks(folded_indices.unique().map(|f| bfe!(f as u64)).collect())
}

/// The words of `elements`, padded with zeros to a multiple of 5, every 5
/// words reversed.
fn chunked_words(elements: &[XFieldElement]) -> Vec<BFieldElement> {
    chunks(elements.iter().flat_map(|x| x.coefficients).collect())
}

/// The words, padded to a multiple of 5, with every chunk of 5 reversed, the
/// order in which `divine 5` and `write_mem 5` put them in memory.
fn chunks(mut words: Vec<BFieldElement>) -> Vec<BFieldElement> {
    words.resize(words.len().next_multiple_of(5), bfe!(0));
    words
        .chunks(5)
        .flat_map(|c| c.iter().rev().copied())
        .collect()
}

/// Write the [STIR parameters](parameter_words) for a padded height to memory.
///
/// ```text
/// BEFORE: _ log2_padded_height
/// AFTER:  _ *stir_parameters
/// ```
///
/// Crashes the VM if `log2_padded_height` is not in
/// `MIN_LOG2_PADDED_HEIGHT..=MAX_LOG2_PADDED_HEIGHT`, or if the STARK has no
/// STIR parameters for it, in which case the Rust verifier rejects as well.
#[derive(Debug, Clone, Copy)]
pub struct DeriveStirFromStark {
    pub stark: Stark,
}

impl DeriveStirFromStark {
    pub const UNSUPPORTED_PADDED_HEIGHT: i128 = 680;
}

impl BasicSnippet for DeriveStirFromStark {
    fn parameters(&self) -> Vec<(DataType, String)> {
        vec![(DataType::U32, "log2_padded_height".to_owned())]
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        vec![(DataType::VoidPointer, "*stir_parameters".to_owned())]
    }

    fn entrypoint(&self) -> String {
        "tasmlib_verifier_stir_derive_from_stark".to_owned()
    }

    fn code(&self, library: &mut Library) -> Vec<LabelledInstruction> {
        let entrypoint = self.entrypoint();
        let dyn_malloc = library.import(Box::new(DynMalloc));

        let mut dispatch = vec![];
        let mut branches = vec![];
        for log2_padded_height in MIN_LOG2_PADDED_HEIGHT..=MAX_LOG2_PADDED_HEIGHT {
            // The Rust verifier rejects padded heights without parameters.
            assert_eq!(Some(LdtChoice::Stir), self.stark.ldt_choice);
            let Ok(stir) = self.stark.stir(1 << log2_padded_height) else {
                continue;
            };
            let label = format!("{entrypoint}_{log2_padded_height}");
            dispatch.extend(triton_asm!(
                dup 1 push {log2_padded_height} eq skiz call {label}
            ));

            let words = parameter_words(&stir);
            let mut write_words = vec![];
            for chunk in words.chunks(5) {
                let pushes = chunk.iter().rev().flat_map(|&w| triton_asm!(push { w }));
                write_words.extend(pushes);
                write_words.extend(triton_asm!(pick {chunk.len()} write_mem {chunk.len()}));
            }
            branches.extend(triton_asm!(
                // _ log2_padded_height 0
                {label}:
                    pop 1
                    call {dyn_malloc}
                    dup 0
                    {&write_words}
                    pop 1
                    // _ log2_padded_height *stir_parameters
                    return
            ));
        }

        triton_asm!(
            // BEFORE: _ log2_padded_height
            // AFTER:  _ *stir_parameters
            {entrypoint}:
                push 0
                {&dispatch}
                // _ log2_padded_height *stir_parameters

                dup 0 push 0 eq push 0 eq
                assert error_id {Self::UNSUPPORTED_PADDED_HEIGHT}

                pick 1 pop 1
                return

            {&branches}
        )
    }
}

/// Verify a STIR proof.
///
/// Returns the indices that the first round queried, with the values of the
/// initial codeword at those indices, as a list of `(u32, XFieldElement)`.
/// Crashes the VM if the proof is invalid.
///
/// ```text
/// BEFORE: _ *vm_proof_iter *stir_parameters
/// AFTER:  _ *revealed_indices_and_values
/// ```
///
/// The parameters are those that [`DeriveStirFromStark`] writes.
///
/// The snippet hashes revealed leaves with the VM's sponge. Since this would
/// destroy the Fiat-Shamir state, it defers all Merkle authentications until
/// after the last sample. The sponge is therefore left in an unspecified
/// state. The authentication paths are read from the non-deterministic
/// digests, one path per distinct folded index, round by round.
///
/// For the quotients of the next round, the snippet reads the zerofier Z of the
/// quotient set, the interpolant A of the answers, and the polynomial H of
/// [`nondeterministic_tokens`] from the secret input. Let γ be the hash, by
/// the stateless instruction `hash`, of these polynomials and of the quotient
/// set and answers. The snippet checks Z(γ) = ∏(γ - p_i), which leaves Z wrong
/// with probability at most n/|F_ext|, and Σ (A(γ) - a_i)/(γ - p_i) = H(γ),
/// which leaves A wrong with probability at most 2n/|F_ext|: if A(p_i) ≠ a_i,
/// the left side, as a rational function of γ, has a pole at p_i.
#[derive(Debug, Clone, Copy, Default)]
pub struct StirVerify;

impl StirVerify {
    pub const WRONG_NUM_OUT_OF_DOMAIN_VALUES: i128 = 681;
    pub const WRONG_NUM_REVEALED_LEAVES: i128 = 682;
    pub const WRONG_LEAF_SIZE_INDICATOR: i128 = 683;
    pub const WRONG_LEAF_LENGTH: i128 = 684;
    pub const FINAL_POLYNOMIAL_DEGREE_TOO_HIGH: i128 = 685;
    pub const FINAL_EVALUATION_MISMATCH: i128 = 686;
    pub const WRONG_ZEROFIER: i128 = 687;
    pub const WRONG_INTERPOLANT: i128 = 688;
    pub const WRONG_CLAIMED_EVALUATION: i128 = 689;
    pub const WRONG_DISTINCT_INDICES: i128 = 690;
    pub const PROOF_HINTS_OUTSIDE_PAGE_0: i128 = 691;

    /// The regions of one dynamically allocated page that hold the
    /// intermediate results. Each region holds at most `2^26` words.
    const REGION_SHIFT: u32 = 26;
    const R_UNIQUE: u32 = 0;
    const R_POSITIONS: u32 = 1;
    const R_POINTS: u32 = 2;
    const R_ANSWERS: u32 = 3;
    const R_OOD_NODES: u32 = 4;
    const R_MERKLE_TASKS: u32 = 5;
    const R_HINTS: u32 = 6;
    /// The claimed values of A and Z at the points of the queried leaves.
    const R_CLAIMS: u32 = 7;
    /// The polynomials that check the claims.
    const R_CLAIM_HINTS: u32 = 8;
}

impl BasicSnippet for StirVerify {
    fn parameters(&self) -> Vec<(DataType, String)> {
        vec![
            (DataType::VoidPointer, "*vm_proof_iter".to_owned()),
            (DataType::VoidPointer, "*stir_parameters".to_owned()),
            (DataType::VoidPointer, "*proof_hints".to_owned()),
        ]
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        let element = DataType::Tuple(vec![DataType::U32, DataType::Xfe]);
        vec![(
            DataType::List(Box::new(element)),
            "*revealed_indices_and_values".to_owned(),
        )]
    }

    fn entrypoint(&self) -> String {
        "tasmlib_verifier_stir_verify".to_owned()
    }

    fn code(&self, library: &mut Library) -> Vec<LabelledInstruction> {
        let ep = self.entrypoint();
        let label = |name: &str| format!("{ep}_{name}");

        let dyn_malloc = library.import(Box::new(DynMalloc));
        let sample_scalar_one = library.import(Box::new(SampleScalarOne));
        let sample_scalars = library.import(Box::new(SampleScalars));
        let sample_indices = library.import(Box::new(SampleIndices));
        let merkle_verify = library.import(Box::new(MerkleVerify));
        let xfe_pow = library.import(Box::new(XfeModPowU32));
        let dequeue = |library: &mut Library, proof_item| {
            library.import(Box::new(DequeueNextAs { proof_item }))
        };
        let next_merkle_root = dequeue(library, ProofItemVariant::MerkleRoot);
        let next_ood_values = dequeue(library, ProofItemVariant::StirOutOfDomainValues);
        let next_response = dequeue(library, ProofItemVariant::StirResponse);
        let next_polynomial = dequeue(library, ProofItemVariant::Polynomial);
        let queried_leafs = field!(StirResponse::queried_leafs);

        // state
        let mut alloc = |n| library.kmalloc(n);
        let v_params = alloc(1);
        let v_iter = alloc(1);
        let v_scratch = alloc(1);
        let v_map = alloc(1);
        let v_out = alloc(1);
        let v_out_done = alloc(1);
        let v_has_pre = alloc(1);
        let v_num_tasks = alloc(1);
        let v_dom_len = alloc(1);
        let v_dom_off = alloc(1);
        let v_dom_gen = alloc(1);
        let v_round_ptr = alloc(1);
        let v_root = alloc(Digest::LEN as u32);
        let v_cur_root = alloc(Digest::LEN as u32);
        let v_alpha = alloc(3);
        let v_r = alloc(3);
        let v_ood_points = alloc(1);
        let v_ood_values = alloc(1);
        let v_t = alloc(1);
        let v_idx = alloc(1);
        let v_leafs = alloc(1);
        let v_folded_len = alloc(1);
        let v_mask = alloc(1);
        let v_log_folded_len = alloc(1);
        let v_omega = alloc(1);
        let v_omega_e = alloc(1);
        let v_count = alloc(1);
        let v_x = alloc(1);
        let v_z = alloc(1);
        let v_values = alloc(1);
        let v_f = [alloc(3), alloc(3), alloc(3), alloc(3)];
        let v_ta = alloc(3);
        let v_tb = alloc(3);
        let v_tc = alloc(3);
        let v_td = alloc(3);
        let v_yp = alloc(3);
        let v_xre = alloc(3);
        let v_re = alloc(3);
        let v_omega_je = alloc(1);
        let v_o = alloc(3);
        let v_dup = alloc(1);
        let v_num_ood = alloc(1);
        let v_n = alloc(1);
        let v_claim = alloc(1);
        // the last 2 words of a leaf, then the padding of `hash_varlen`
        let v_leaf_tail = alloc(10);
        let v_hz = alloc(3);
        let v_e = alloc(1);
        let v_abase = alloc(1);
        let v_hbase = alloc(1);
        let v_gamma = alloc(3);
        let v_prod = alloc(3);
        let v_sum = alloc(3);
        let v_zg = alloc(3);
        let v_ag = alloc(3);
        let v_hg = alloc(3);
        let v_poly = alloc(1);

        let ld = |a: &StaticAllocation| triton_asm!(push {a.read_address()} read_mem {a.num_words()} pop 1);
        let st = |a: &StaticAllocation| triton_asm!(push {a.write_address()} write_mem {a.num_words()} pop 1);
        let region = |r: u32| {
            let offset = u64::from(r) << Self::REGION_SHIFT;
            triton_asm!(push {v_scratch.read_address()} read_mem 1 pop 1 addi {offset})
        };
        let neg = triton_asm!(push -1 xb_mul);
        let xfe_eq = triton_asm!(pick 3 eq place 4 pick 2 eq place 3 eq mul mul);
        let read_xfe_at = |r: u32, stride: usize, extra: usize| {
            // _ i -> _ i [xfe at region r + stride·i + extra]
            triton_asm!(
                {&region(r)} dup 1 push {stride} mul add addi {extra + 2}
                read_mem 3 pop 1
            )
        };

        let round_loop = label("round_loop");
        let process_queries = label("process_queries");
        let dedup_loop = label("dedup_loop");
        let divine_unique_loop = label("divine_unique_loop");
        let unique_loop = label("unique_loop");
        let write_output = label("write_output");
        let write_output_loop = label("write_output_loop");
        let compute_answer = label("compute_answer");
        let copy_values = label("copy_values");
        let fold = label("fold");
        let quotient_values = label("quotient_values");
        let quotient_at = label("quotient_at");
        let dc_degenerate = label("dc_degenerate");
        let dc_regular = label("dc_regular");
        let collect_ood = label("collect_ood");
        let collect_ood_loop = label("collect_ood_loop");
        let dup_in_domain_loop = label("dup_in_domain_loop");
        let dup_in_domain = label("dup_in_domain");
        let dup_ood_loop = label("dup_ood_loop");
        let append_ood = label("append_ood");
        let precompute = label("precompute");
        let final_round = label("final_round");
        let merkle_loop = label("merkle_loop");
        let divine_loop = label("divine_loop");
        let absorb_loop = label("absorb_loop");
        let horner_loop = label("horner_loop");
        let in_domain_node_loop = label("in_domain_node_loop");
        let ood_node_loop = label("ood_node_loop");
        let node_term = label("node_term");
        let claims_check = label("claims_check");
        let claims_assert = label("claims_assert");

        let read_param =
            |offset: usize| triton_asm!({&ld(&v_params)} addi {offset} read_mem 1 pop 1);

        // omega^(j e), for j < 5
        let omega_je = |j: usize| match j {
            0 => triton_asm!(push 1),
            1 => ld(&v_omega_e),
            2 => triton_asm!({&ld(&v_omega_e)} dup 0 mul),
            _ => triton_asm!({&ld(&v_omega_e)} dup 0 dup 0 mul mul),
        };
        let quotient_per_root = (0..4)
            .flat_map(|j| {
                triton_asm!(
                    {&ld(&v_values)} addi {3 * j} call {quotient_at} {&st(&v_f[j])}
                    {&ld(&v_z)} {&ld(&v_omega)} mul {&st(&v_z)}
                    {&omega_je(j + 1)} {&st(&v_omega_je)}
                    {&ld(&v_claim)} addi 6 {&st(&v_claim)}
                )
            })
            .collect_vec();
        // _ [d] -> _ [d'], absorbing ceil(len/5) chunks of 5 words at base
        let absorb = |base: Vec<LabelledInstruction>, len: Vec<LabelledInstruction>| {
            triton_asm!(
                {&base} addi -1
                {&len} addi 4 push 5 swap 1 div_mod pop 1 push 5 mul addi -1
                {&base} add
                place 6 place 6
                call {absorb_loop}
                pick 6 pick 6 pop 2
            )
        };
        let absorb_quotient_set = [
            absorb(region(Self::R_POINTS), ld(&v_count)),
            absorb(
                region(Self::R_ANSWERS),
                triton_asm!({&ld(&v_count)} push 3 mul),
            ),
        ]
        .concat();
        // _ [d] -> _ [d'], reading `len` extension-field elements into
        // region r, padded to a multiple of 5 words, and absorbing them
        let divine_into = |r: u32, len: Vec<LabelledInstruction>| {
            triton_asm!(
                {&len} push 3 mul addi 4 push 5 swap 1 div_mod pop 1 push 5 mul
                {&region(r)} add
                {&region(r)}
                place 6 place 6
                call {divine_loop}
                pick 6 pick 6 pop 2
            )
        };
        let zero_digest = triton_asm!(push 0 push 0 push 0 push 0 push 0);
        let start_sums = triton_asm!(
            push 0 push 0 push 1 {&st(&v_prod)}
            push 0 push 0 push 0 {&st(&v_sum)}
            {&ld(&v_count)} push 0 call {in_domain_node_loop} pop 2
        );
        // the polynomial with `len` coefficients at `base`, at gamma
        let horner = |base: Vec<LabelledInstruction>,
                      len: Vec<LabelledInstruction>,
                      leading_one: bool,
                      target: &StaticAllocation| {
            triton_asm!(
                {&base} addi -1
                {&base} {&len} push 3 mul add addi -1
                push 0 push 0 push {u64::from(leading_one)}
                call {horner_loop}
                {&st(target)} pop 2
            )
        };
        let part_0 = triton_asm!(
            // BEFORE: _ *vm_proof_iter *stir_parameters
            // AFTER:  _ *revealed_indices_and_values
            {ep}:
                {&st(&v_map)}
                {&st(&v_params)}
                {&st(&v_iter)}
                push 0 push 0 push 0 push 0 push 0 push 0 push 0 push 1
                push {v_leaf_tail.write_address() + bfe!(2)} write_mem 5 write_mem 3 pop 1
                call {dyn_malloc} {&st(&v_scratch)}
                call {dyn_malloc} {&st(&v_out)}
                push 0 {&st(&v_out_done)}
                push 0 {&st(&v_has_pre)}
                push 0 {&st(&v_num_tasks)}
                push 0 {&st(&v_e)}
                push 0 {&st(&v_num_ood)}
                {&read_param(param::DOMAIN_LENGTH)} {&st(&v_dom_len)}

                // The proof hints, `ProofHints::len` = domain length / 2
                // words, lie in page 0, which the snippet never writes.
                {&ld(&v_map)} split pick 1 push 0 eq
                assert error_id {Self::PROOF_HINTS_OUTSIDE_PAGE_0}
                {&ld(&v_dom_len)} push 2 swap 1 div_mod pop 1 add
                split pop 1 push 0 eq
                assert error_id {Self::PROOF_HINTS_OUTSIDE_PAGE_0}
                {&read_param(param::DOMAIN_OFFSET)} {&st(&v_dom_off)}
                {&read_param(param::DOMAIN_GENERATOR)} {&st(&v_dom_gen)}
                {&ld(&v_params)} addi {param::ROUNDS} {&st(&v_round_ptr)}

                {&ld(&v_iter)} call {next_merkle_root}
                addi {Digest::LEN - 1} read_mem {Digest::LEN} pop 1
                {&st(&v_root)}

                {&read_param(param::NUM_ROUNDS)}
                call {round_loop}
                pop 1

                call {final_round}

                {&ld(&v_num_tasks)} push 0
                call {merkle_loop}
                pop 2

                {&ld(&v_out)}
                return

            // _ rounds_left
            {round_loop}:
                dup 0 push 0 eq skiz return

                call {sample_scalar_one} {&st(&v_alpha)}
                {&ld(&v_iter)} call {next_merkle_root}
                addi {Digest::LEN - 1} read_mem {Digest::LEN} pop 1
                {&st(&v_cur_root)}

                {&ld(&v_round_ptr)} addi 1 read_mem 1 pop 1
                call {sample_scalars} {&st(&v_ood_points)}

                {&ld(&v_iter)} call {next_ood_values}
                dup 0 read_mem 1 pop 1
                {&ld(&v_round_ptr)} addi 1 read_mem 1 pop 1
                eq assert error_id {Self::WRONG_NUM_OUT_OF_DOMAIN_VALUES}
                {&st(&v_ood_values)}

                {&ld(&v_round_ptr)} read_mem 1 pop 1
                call {process_queries}

                call {collect_ood}
                call {sample_scalar_one} {&st(&v_r)}
                call {precompute}
                push 1 {&st(&v_has_pre)}

                {&ld(&v_dom_len)} push 2 swap 1 div_mod pop 1 {&st(&v_dom_len)}
                {&ld(&v_dom_gen)} dup 0 mul {&st(&v_dom_gen)}
                {&ld(&v_dom_off)} dup 0 dup 0 mul mul {&st(&v_dom_off)}
                {&ld(&v_cur_root)} {&st(&v_root)}
                {&ld(&v_round_ptr)} addi 2 {&st(&v_round_ptr)}

                addi -1
                recurse

        );
        let part_1 = triton_asm!(
            // _ t -> _
            {process_queries}:
                dup 0 {&st(&v_t)}
                {&ld(&v_dom_len)}
                call {sample_indices} {&st(&v_idx)}
                {&ld(&v_iter)} call {next_response}
                {&queried_leafs}
                {&st(&v_leafs)}

                {&ld(&v_dom_len)} push 4 swap 1 div_mod pop 1
                dup 0 {&st(&v_folded_len)}
                dup 0 addi -1 {&st(&v_mask)}
                log_2_floor {&st(&v_log_folded_len)}
                {&ld(&v_folded_len)} {&ld(&v_dom_gen)} pow {&st(&v_omega)}
                {&ld(&v_e)} {&ld(&v_omega)} pow {&st(&v_omega_e)}

                // The distinct folded indices, in order of first occurrence,
                // are a hint. There is one per revealed leaf.
                {&ld(&v_leafs)} read_mem 1 pop 1 {&st(&v_count)}
                {&ld(&v_count)} addi 4 push 5 swap 1 div_mod pop 1 push 5 mul
                {&region(Self::R_UNIQUE)} add {&region(Self::R_UNIQUE)}
                call {divine_unique_loop}
                pop 2

                // The position of a query is map[f], a word of the initial
                // memory, with u_position = f. The map of a round with folded
                // length L lives at *proof_hints + L; see `ProofHints`.
                // Positions occur in order: each is at most 1 + the largest
                // so far, and the largest ends up 1 less than the count.
                // So the u_k are exactly the distinct folded indices, in order
                // of first occurrence: map is a function, so a repeated u_k
                // would leave all but one of its positions unreachable.
                {&ld(&v_map)} {&ld(&v_folded_len)} add
                {&ld(&v_mask)} {&region(Self::R_UNIQUE)}
                {&ld(&v_idx)} addi 1 dup 0 {&ld(&v_t)} add swap 1
                {&region(Self::R_POSITIONS)}
                push -1
                call {dedup_loop}
                place 6 pop 5 pop 1
                addi 1 {&ld(&v_count)}
                eq assert error_id {Self::WRONG_NUM_REVEALED_LEAVES}

                {&ld(&v_has_pre)} skiz call {claims_check}
                {&region(Self::R_CLAIMS)} {&st(&v_claim)}

                {&ld(&v_count)} push 0
                call {unique_loop}
                pop 2
                {&ld(&v_has_pre)} skiz call {claims_assert}

                {&ld(&v_out_done)} push 0 eq
                skiz call {write_output}
                return

            // _ *stop *ptr
            {divine_unique_loop}:
                dup 1 dup 1 eq skiz return
                divine 5 pick 5 write_mem 5
                recurse

            // _ map mask *u *stop *idx *pos m, with m the largest position so far
            {dedup_loop}:
                dup 3 dup 3 eq skiz return
                pick 2 read_mem 1 addi 2 place 3
                dup 6 and
                // _ map mask *u *stop *idx *pos m f

                dup 0 dup 8 add read_mem 1 pop 1
                dup 0 dup 7 add read_mem 1 pop 1
                pick 2 eq assert error_id {Self::WRONG_DISTINCT_INDICES}
                // _ map mask *u *stop *idx *pos m pos

                dup 1 addi 2 dup 1 lt
                assert error_id {Self::WRONG_DISTINCT_INDICES}
                dup 1 addi 1 dup 1 eq
                pick 2 add
                // _ map mask *u *stop *idx *pos pos m'

                place 2 pick 1 write_mem 1 place 1
                recurse

            // _ count u
            {unique_loop}:
                dup 1 dup 1 eq skiz return
                {&ld(&v_leafs)} dup 1 push 14 mul add addi 1
                // _ count u *leaf

                dup 0 addi 1 read_mem 2 pop 1
                push 13 eq assert error_id {Self::WRONG_LEAF_SIZE_INDICATOR}
                push {FOLDING_FACTOR} eq assert error_id {Self::WRONG_LEAF_LENGTH}

                // record the Merkle authentication for later
                {&ld(&v_root)}
                {&ld(&v_log_folded_len)}
                {&region(Self::R_UNIQUE)} dup 8 add read_mem 1 pop 1
                dup 7 addi 2
                {&region(Self::R_MERKLE_TASKS)} {&ld(&v_num_tasks)} push 8 mul add
                write_mem 5 write_mem 3 pop 1
                {&ld(&v_num_tasks)} addi 1 {&st(&v_num_tasks)}

                // root of the query: x = offset · generator^f
                {&region(Self::R_UNIQUE)} dup 2 add read_mem 1 pop 1
                {&ld(&v_dom_gen)} pow {&ld(&v_dom_off)} mul
                dup 0 dup 0 mul dup 0 mul
                {&region(Self::R_POINTS)} dup 4 add write_mem 1 pop 1
                // _ count u *leaf x

                pick 1 addi 2
                call {compute_answer}
                {&region(Self::R_ANSWERS)} dup 4 push 3 mul add write_mem 3 pop 1

                addi 1
                recurse

            {write_output}:
                push 1 {&st(&v_out_done)}
                {&ld(&v_t)} {&ld(&v_out)} write_mem 1 pop 1
                {&ld(&v_t)} push 0
                call {write_output_loop}
                pop 2
                return

            // _ t j
            {write_output_loop}:
                dup 1 dup 1 eq skiz return
                {&ld(&v_idx)} dup 1 addi 1 add read_mem 1 pop 1
                dup 0 {&ld(&v_folded_len)} swap 1 div_mod pop 1
                push 3 mul
                {&region(Self::R_POSITIONS)} dup 3 add read_mem 1 pop 1
                push 14 mul {&ld(&v_leafs)} add addi 3 add
                addi 2 read_mem 3 pop 1
                // _ t j idx [value]
                {&ld(&v_out)} dup 5 push 4 mul add addi 1
                write_mem 4 pop 1
                addi 1
                recurse

        );
        let part_2 = triton_asm!(
            // _ x *values -> _ [answer]
            {compute_answer}:
                {&st(&v_values)}
                {&st(&v_x)}
                {&ld(&v_has_pre)} skiz call {quotient_values}
                {&ld(&v_has_pre)} push 0 eq skiz call {copy_values}
                call {fold}
                return

            {copy_values}:
                {&ld(&v_values)} addi 2 read_mem 3 pop 1 {&st(&v_f[0])}
                {&ld(&v_values)} addi 5 read_mem 3 pop 1 {&st(&v_f[1])}
                {&ld(&v_values)} addi 8 read_mem 3 pop 1 {&st(&v_f[2])}
                {&ld(&v_values)} addi 11 read_mem 3 pop 1 {&st(&v_f[3])}
                return

            // Evaluate at alpha the polynomial of degree less than 4 that
            // takes the values f_j at x·omega^j, using omega^2 = -1.
            // _ -> _ [answer]
            {fold}:
                {&ld(&v_alpha)} {&ld(&v_x)} invert xb_mul {&st(&v_yp)}
                {&ld(&v_f[0])} {&ld(&v_f[2])} xx_add {&st(&v_ta)}
                {&ld(&v_f[1])} {&ld(&v_f[3])} xx_add {&st(&v_tb)}
                {&ld(&v_f[0])} {&ld(&v_f[2])} {&neg} xx_add {&st(&v_tc)}
                {&ld(&v_f[1])} {&ld(&v_f[3])} {&neg} xx_add
                {&ld(&v_omega)} xb_mul {&st(&v_td)}

                {&ld(&v_tc)} {&ld(&v_td)} xx_add
                {&ld(&v_yp)} xx_mul {&ld(&v_ta)} {&ld(&v_tb)} {&neg} xx_add xx_add
                {&ld(&v_yp)} xx_mul {&ld(&v_tc)} {&ld(&v_td)} {&neg} xx_add xx_add
                {&ld(&v_yp)} xx_mul {&ld(&v_ta)} {&ld(&v_tb)} xx_add xx_add
                push {BFieldElement::new(4).inverse()} xb_mul
                return

            // Quotient and degree-correct the values of the leaf.
            {quotient_values}:
                {&ld(&v_re)} {&ld(&v_e)} {&ld(&v_x)} pow xb_mul {&st(&v_xre)}

                {&ld(&v_x)} {&st(&v_z)}
                push 1 {&st(&v_omega_je)}
                {&quotient_per_root}
                return

        );
        let part_3 = triton_asm!(
            // _ *v -> _ [f]
            {quotient_at}:
                // the claimed values a = A(z) and b = Z(z)
                {&ld(&v_claim)} addi 5 read_mem 3 read_mem 3 pop 1
                // _ *v [b] [a]

                // sum += (A(gamma) - a)/(gamma - z),
                // prod += (Z(gamma) - b)/(gamma - z)
                {&ld(&v_gamma)} {&ld(&v_z)} push -1 mul add x_invert
                dup 5 dup 5 dup 5 {&neg} {&ld(&v_ag)} xx_add
                dup 5 dup 5 dup 5 xx_mul {&ld(&v_sum)} xx_add {&st(&v_sum)}
                dup 8 dup 8 dup 8 {&neg} {&ld(&v_zg)} xx_add
                xx_mul {&ld(&v_prod)} xx_add {&st(&v_prod)}
                // _ *v [b] [a]

                // (v - a) / b
                {&neg} dup 6 addi 2 read_mem 3 pop 1 xx_add
                pick 5 pick 5 pick 5 x_invert xx_mul
                // _ *v [q]

                // degree correction (1 - (r z)^e) / (1 - r z), or e if r z = 1
                {&ld(&v_r)} {&ld(&v_z)} xb_mul {&neg} push 1 add
                dup 2 dup 2 dup 2
                push 0 eq swap 1 push 0 eq mul swap 1 push 0 eq mul
                // _ *v [q] [d] (d == 0)
                dup 0 skiz call {dc_degenerate}
                push 0 eq skiz call {dc_regular}
                xx_mul
                pick 3 pop 1
                return

            // _ [d] -> _ [e]
            {dc_degenerate}:
                pop 3 {&ld(&v_e)} push 0 push 0 pick 2
                return

            // _ [d] -> _ [(1 - (r z)^e) / d]
            {dc_regular}:
                x_invert
                {&ld(&v_xre)} {&ld(&v_omega_je)} xb_mul {&neg} push 1 add
                xx_mul
                return

        );
        let part_4 = triton_asm!(
            // Collect the out-of-domain points and answers that are distinct
            // from all in-domain points and from each other.
            {collect_ood}:
                push 0 {&st(&v_num_ood)}
                {&ld(&v_round_ptr)} addi 1 read_mem 1 pop 1 push 0
                call {collect_ood_loop}
                pop 2
                return

            // _ s k
            {collect_ood_loop}:
                dup 1 dup 1 eq skiz return
                {&ld(&v_ood_points)} dup 1 push 3 mul add addi 3 read_mem 3 pop 1
                {&st(&v_o)}
                push 0 {&st(&v_dup)}
                // only a point in the base field can be in the domain
                {&ld(&v_o)} pop 1 push 0 eq swap 1 push 0 eq mul
                skiz call {dup_in_domain}
                {&ld(&v_num_ood)} push 0 call {dup_ood_loop} pop 2
                {&ld(&v_dup)} push 0 eq skiz call {append_ood}
                addi 1
                recurse

            {dup_in_domain}:
                {&ld(&v_count)} push 0 call {dup_in_domain_loop} pop 2
                return

            // _ count u
            {dup_in_domain_loop}:
                dup 1 dup 1 eq skiz return
                {&region(Self::R_POINTS)} dup 1 add read_mem 1 pop 1
                push 0 push 0 pick 2
                {&ld(&v_o)} {&xfe_eq}
                {&ld(&v_dup)} add {&st(&v_dup)}
                addi 1
                recurse

            // _ n k
            {dup_ood_loop}:
                dup 1 dup 1 eq skiz return
                {&read_xfe_at(Self::R_OOD_NODES, 6, 0)}
                {&ld(&v_o)} {&xfe_eq}
                {&ld(&v_dup)} add {&st(&v_dup)}
                addi 1
                recurse

            // _ s k
            {append_ood}:
                {&ld(&v_o)}
                {&region(Self::R_OOD_NODES)} {&ld(&v_num_ood)} push 6 mul add
                write_mem 3
                {&ld(&v_ood_values)} dup 2 push 3 mul add addi 3 read_mem 3 pop 1
                pick 3 write_mem 3 pop 1
                {&ld(&v_num_ood)} addi 1 {&st(&v_num_ood)}
                return

        );
        let part_5 = triton_asm!(
            // Read Z, A and H of the quotient set from the secret input, check
            // them at gamma, and split Z and A by residue class of the
            // coefficient index modulo 4.
            {precompute}:
                {&ld(&v_count)} {&ld(&v_num_ood)} add {&st(&v_n)}
                {&ld(&v_n)} addi 1 {&st(&v_e)}
                {&ld(&v_e)} {&ld(&v_r)} call {xfe_pow} {&st(&v_re)}
                {&region(Self::R_HINTS)} {&ld(&v_n)} push 3 mul add {&st(&v_abase)}
                {&ld(&v_abase)} {&ld(&v_n)} push 3 mul add {&st(&v_hbase)}

                {&zero_digest}
                {&divine_into(Self::R_HINTS, triton_asm!({&ld(&v_n)} push 3 mul addi -1))}
                {&absorb_quotient_set}
                {&absorb(region(Self::R_OOD_NODES), triton_asm!({&ld(&v_num_ood)} push 6 mul))}
                pop 2 {&st(&v_gamma)}

                {&horner(region(Self::R_HINTS), ld(&v_n), true, &v_zg)}
                {&horner(ld(&v_abase), ld(&v_n), false, &v_ag)}
                {&horner(ld(&v_hbase), triton_asm!({&ld(&v_n)} addi -1), false, &v_hg)}

                {&start_sums}
                {&ld(&v_num_ood)} push 0 call {ood_node_loop} pop 2
                {&ld(&v_prod)} {&ld(&v_zg)} {&xfe_eq}
                assert error_id {Self::WRONG_ZEROFIER}
                {&ld(&v_sum)} {&ld(&v_hg)} {&xfe_eq}
                assert error_id {Self::WRONG_INTERPOLANT}
                return

            // Read the claimed values of A and Z at the 4 points w of each
            // distinct queried leaf, and H_A = Σ (A - A(w))/(X - w) and
            // H_Z = Σ (Z - Z(w))/(X - w). Check the claims at a new point
            // gamma, which also depends on the previous gamma, and so on A and
            // Z.
            {claims_check}:
                {&ld(&v_gamma)} push 0 push 0
                {&divine_into(Self::R_CLAIMS, triton_asm!({&ld(&v_count)} push 8 mul))}
                {&divine_into(Self::R_CLAIM_HINTS, triton_asm!({&ld(&v_n)} push 2 mul))}
                {&absorb(region(Self::R_UNIQUE), ld(&v_count))}
                pop 2 {&st(&v_gamma)}

                {&horner(region(Self::R_HINTS), ld(&v_n), true, &v_zg)}
                {&horner(ld(&v_abase), ld(&v_n), false, &v_ag)}
                {&horner(region(Self::R_CLAIM_HINTS), ld(&v_n), false, &v_hg)}
                {&horner(
                    triton_asm!({&region(Self::R_CLAIM_HINTS)} {&ld(&v_n)} push 3 mul add),
                    ld(&v_n),
                    false,
                    &v_hz
                )}
                push 0 push 0 push 0 {&st(&v_sum)}
                push 0 push 0 push 0 {&st(&v_prod)}
                return

            // The sums of the claims, accumulated in `quotient_at`.
            {claims_assert}:
                {&ld(&v_sum)} {&ld(&v_hg)} {&xfe_eq}
                assert error_id {Self::WRONG_CLAIMED_EVALUATION}
                {&ld(&v_prod)} {&ld(&v_hz)} {&xfe_eq}
                assert error_id {Self::WRONG_CLAIMED_EVALUATION}
                return

            // Read 5 words at a time into memory, and absorb them.
            // _ *stop *ptr [d]
            {divine_loop}:
                dup 5 dup 7 eq skiz return
                divine 5 dup 4 dup 4 dup 4 dup 4 dup 4
                pick 15 write_mem 5 place 10 hash
                recurse

            // _ *stop *ptr [d]
            {absorb_loop}:
                dup 5 dup 7 eq skiz return
                pick 5 read_mem 5 place 10 hash
                recurse

            // _ *stop *ptr [acc]
            {horner_loop}:
                dup 3 dup 5 eq skiz return
                {&ld(&v_gamma)} xx_mul
                pick 3 read_mem 3 place 6 xx_add
                recurse

            // _ m i
            {in_domain_node_loop}:
                dup 1 dup 1 eq skiz return
                {&region(Self::R_POINTS)} dup 1 add read_mem 1 pop 1 push 0 push 0 pick 2
                {&region(Self::R_ANSWERS)} dup 4 push 3 mul add addi 2 read_mem 3 pop 1
                call {node_term}
                addi 1
                recurse

            // _ n k
            {ood_node_loop}:
                dup 1 dup 1 eq skiz return
                {&read_xfe_at(Self::R_OOD_NODES, 6, 0)}
                {&region(Self::R_OOD_NODES)} dup 4 push 6 mul add addi 5 read_mem 3 pop 1
                call {node_term}
                addi 1
                recurse

            // prod *= gamma - p; sum += (A(gamma) - a)/(gamma - p)
            // _ [p] [a] -> _
            {node_term}:
                {&neg} {&ld(&v_ag)} xx_add
                pick 5 pick 5 pick 5 {&neg} {&ld(&v_gamma)} xx_add
                dup 2 dup 2 dup 2 {&ld(&v_prod)} xx_mul {&st(&v_prod)}
                x_invert xx_mul {&ld(&v_sum)} xx_add {&st(&v_sum)}
                return

        );
        let part_7 = triton_asm!(
            {final_round}:
                call {sample_scalar_one} {&st(&v_alpha)}
                {&ld(&v_iter)} call {next_polynomial} addi 1 {&st(&v_poly)}

                {&read_param(param::FINAL_DEGREE)} addi 2
                {&ld(&v_poly)} read_mem 1 pop 1
                lt assert error_id {Self::FINAL_POLYNOMIAL_DEGREE_TOO_HIGH}

                {&read_param(param::FINAL_NUM_QUERIES)}
                call {process_queries}

                // P(p_i) = a_i for all i, checked at gamma
                {&ld(&v_poly)} read_mem 1 pop 1 {&st(&v_n)}
                {&zero_digest}
                {&divine_into(Self::R_HINTS, ld(&v_n))}
                {&absorb(triton_asm!({&ld(&v_poly)} addi 1), triton_asm!({&ld(&v_n)} push 3 mul))}
                {&absorb_quotient_set}
                pop 2 {&st(&v_gamma)}
                {&horner(triton_asm!({&ld(&v_poly)} addi 1), ld(&v_n), false, &v_ag)}
                {&horner(region(Self::R_HINTS), ld(&v_n), false, &v_hg)}
                {&start_sums}
                {&ld(&v_sum)} {&ld(&v_hg)} {&xfe_eq}
                assert error_id {Self::FINAL_EVALUATION_MISMATCH}
                return

            // _ n i
            {merkle_loop}:
                dup 1 dup 1 eq skiz return
                {&region(Self::R_MERKLE_TASKS)} dup 1 push 8 mul add addi 7
                read_mem 5 read_mem 3 pop 1
                // _ n i [root] height index *leaf
                // `hash_varlen` of the 12 words of the leaf, inlined.
                // `sponge_absorb_mem` overwrites the 4 words below the pointer.
                push 0 push 0 push 0 push 0 pick 4
                sponge_init
                sponge_absorb_mem
                addi 1 read_mem 2 pop 1
                push {v_leaf_tail.write_address()} write_mem 2
                addi -2 sponge_absorb_mem
                pop 5
                sponge_squeeze pick 9 pick 9 pick 9 pick 9 pick 9 pop 5
                call {merkle_verify}
                addi 1
                recurse
        );

        [part_0, part_1, part_2, part_3, part_4, part_5, part_7].concat()
    }
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use rand::prelude::*;
    use triton_vm::isa::error::InstructionError;
    use triton_vm::twenty_first::math::polynomial::Polynomial;
    use twenty_first::prelude::Sponge;

    use super::*;
    use crate::empty_stack;
    use crate::memory::encode_to_memory;
    use crate::test_prelude::*;

    type TokenModification<'a> = dyn Fn(&mut Vec<BFieldElement>) + 'a;
    type ProofModification = dyn Fn(&mut ProofStream);

    fn stark() -> Stark {
        let stark = Stark::default().with_ldt_choice(LdtChoice::Stir);
        if std::env::var("CONJECTURED").is_ok() {
            return stark.with_soundness(triton_vm::low_degree_test::ProximityRegime::Conjectured);
        }
        stark
    }

    /// An honest STIR proof stream for a random polynomial of maximal degree.
    fn honest_proof_stream(stir: &Stir, seed: u64) -> ProofStream {
        let mut rng = StdRng::seed_from_u64(seed);
        let domain = stir.initial_domain();
        let max_degree = domain.len() >> stark().log2_ldt_expansion_factor;
        let coefficients = (0..max_degree).map(|_| rng.random()).collect_vec();
        let codeword =
            Polynomial::new(coefficients).fast_coset_evaluate(domain.offset(), domain.len());
        let mut proof_stream = ProofStream::new();
        stir.prove(&codeword, &mut proof_stream).unwrap();
        ProofStream {
            items: proof_stream.items,
            items_index: 0,
            sponge: Tip5::init(),
        }
    }

    /// The program and non-determinism that run [`StirVerify`] after
    /// [`DeriveStirFromStark`] on the proof stream.
    fn program_and_nondeterminism(
        log2_padded_height: u32,
        proof_stream: &ProofStream,
        digests: Vec<Digest>,
        tokens: Vec<BFieldElement>,
        hints: ProofHints,
    ) -> (Program, NonDeterminism) {
        let mut library = Library::new();
        let derive = library.import(Box::new(DeriveStirFromStark { stark: stark() }));
        let verify = library.import(Box::new(StirVerify));

        let mut memory = HashMap::new();
        let vm_proof_iter_pointer = bfe!(0);
        let proof_iter_current_item_pointer = vm_proof_iter_pointer + bfe!(2);
        let proof_iter_pointer = encode_to_memory(&mut memory, vm_proof_iter_pointer, proof_stream);
        let end = encode_to_memory(
            &mut memory,
            proof_iter_pointer,
            &proof_iter_current_item_pointer,
        );
        hints.write_to_memory(&mut memory, end);

        let code = triton_asm!(
            sponge_init
            push {proof_iter_pointer}
            push {log2_padded_height}
            call {derive}
            push {end}
            call {verify}
            halt
            {&library.all_imports()}
        );
        let nondeterminism = NonDeterminism::new(tokens)
            .with_ram(memory)
            .with_digests(digests);
        (Program::new(&code), nondeterminism)
    }

    #[test]
    #[ignore = "prints a profile; for performance work"]
    fn profile() {
        let log2_padded_height = std::env::var("LPH").map_or(12, |v| v.parse().unwrap());
        let stir = stir_for(&stark(), log2_padded_height);
        let proof_stream = honest_proof_stream(&stir, 0);
        let (digests, postscript) =
            extract_nondeterministic_digests(&stir, &mut proof_stream.clone());
        let tokens = nondeterministic_tokens(&postscript);
        let map = ProofHints::new(&postscript);
        let (program, nondeterminism) =
            program_and_nondeterminism(log2_padded_height, &proof_stream, digests, tokens, map);
        println!(
            "rounds (t, s): {:?}, final t: {}",
            stir.round_queries(),
            stir.final_num_in_domain_queries()
        );
        // exclusive cycles and RAM rows per subroutine
        let mut vm_state = VMState::new(program.clone(), PublicInput::default(), nondeterminism);
        let mut counts = HashMap::<String, (u64, u64)>::new();
        let mut segment = 0;
        while !vm_state.halting {
            let here = program.label_for_address(vm_state.instruction_pointer as u64);
            if here.ends_with("_round_loop") || here.ends_with("_final_round") {
                segment += 1;
            }
            let callee = vm_state
                .jump_stack
                .last()
                .map(|&(_, dest)| program.label_for_address(dest.value()))
                .unwrap_or_default();
            use triton_vm::isa::instruction::Instruction;
            let ram_rows = match vm_state.current_instruction().unwrap() {
                Instruction::ReadMem(n) | Instruction::WriteMem(n) => n.num_words() as u64,
                Instruction::XbDotStep => 4,
                Instruction::XxDotStep => 6,
                Instruction::SpongeAbsorbMem => 10,
                Instruction::MerkleStepMem => 5,
                _ => 0,
            };
            let callee = if std::env::var("BY_ROUND").is_ok() {
                format!("{segment} {callee}")
            } else {
                callee
            };
            let entry = counts.entry(callee).or_default();
            entry.0 += 1;
            entry.1 += ram_rows;
            vm_state.step().unwrap();
        }
        let (cycles, ram): (u64, u64) = (
            counts.values().map(|c| c.0).sum(),
            counts.values().map(|c| c.1).sum(),
        );
        println!("total: {cycles} cycles, {ram} RAM rows");
        for (label, (c, r)) in counts
            .into_iter()
            .sorted_by_key(|(_, (c, _))| std::cmp::Reverse(*c))
        {
            println!("{c:>10} {r:>10}  {label}");
        }
    }

    /// Run [`StirVerify`] after [`DeriveStirFromStark`] on the proof stream,
    /// with the proof hints right after it.
    fn run_tasm(
        log2_padded_height: u32,
        proof_stream: &ProofStream,
        digests: Vec<Digest>,
        tokens: Vec<BFieldElement>,
        hints: ProofHints,
    ) -> Result<VMState, InstructionError> {
        run_tasm_with_hints_at(
            log2_padded_height,
            proof_stream,
            digests,
            tokens,
            hints,
            None,
        )
    }

    /// [`run_tasm`], with the proof hints at the given address.
    fn run_tasm_with_hints_at(
        log2_padded_height: u32,
        proof_stream: &ProofStream,
        digests: Vec<Digest>,
        tokens: Vec<BFieldElement>,
        hints: ProofHints,
        hints_pointer: Option<BFieldElement>,
    ) -> Result<VMState, InstructionError> {
        let mut library = Library::new();
        let derive = library.import(Box::new(DeriveStirFromStark { stark: stark() }));
        let verify = library.import(Box::new(StirVerify));

        let mut memory = HashMap::new();
        let vm_proof_iter_pointer = bfe!(0);
        let proof_iter_current_item_pointer = vm_proof_iter_pointer + bfe!(2);
        let proof_iter_pointer = encode_to_memory(&mut memory, vm_proof_iter_pointer, proof_stream);
        let end = encode_to_memory(
            &mut memory,
            proof_iter_pointer,
            &proof_iter_current_item_pointer,
        );
        let hints_pointer = hints_pointer.unwrap_or(end);
        hints.write_to_memory(&mut memory, hints_pointer);

        let code = triton_asm!(
            sponge_init
            push {proof_iter_pointer}
            push {log2_padded_height}
            call {derive}
            push {hints_pointer}
            call {verify}
            halt
            {&library.all_imports()}
        );
        let program = Program::new(&code);
        let nondeterminism = NonDeterminism::new(tokens)
            .with_ram(memory)
            .with_digests(digests);
        let mut vm_state = VMState::new(program, PublicInput::default(), nondeterminism);
        vm_state.op_stack.stack = empty_stack();
        vm_state.run().map(|()| vm_state)
    }

    fn assert_revealed(vm_state: &VMState, expected: &[(u32, XFieldElement)]) {
        let pointer = *vm_state.op_stack.stack.last().unwrap();
        let expected = expected.to_vec().encode();
        let actual = (0..expected.len())
            .map(|i| {
                vm_state
                    .ram
                    .get(&(pointer + bfe!(i as u64)))
                    .copied()
                    .unwrap_or_default()
            })
            .collect_vec();
        assert_eq!(expected, actual);
    }

    fn assert_agreement(log2_padded_height: u32, seed: u64) -> VMState {
        let stir = stir_for(&stark(), log2_padded_height);
        let proof_stream = honest_proof_stream(&stir, seed);
        let mut rust_stream = proof_stream.clone();
        let (digests, postscript) = extract_nondeterministic_digests(&stir, &mut rust_stream);
        let expected = postscript
            .first_round_indices()
            .iter()
            .map(|&i| i as u32)
            .zip_eq(postscript.partial_first_codeword.iter().copied())
            .collect_vec();

        let tokens = nondeterministic_tokens(&postscript);

        let map = ProofHints::new(&postscript);
        let vm_state = run_tasm(log2_padded_height, &proof_stream, digests, tokens, map).unwrap();
        assert_revealed(&vm_state, &expected);
        vm_state
    }

    #[test]
    fn honest_proofs_are_accepted_with_the_same_revealed_values() {
        for log2_padded_height in [8, 11, 12, 13, 14, 15] {
            let vm_state = assert_agreement(log2_padded_height, u64::from(log2_padded_height));
            println!(
                "log2 padded height {log2_padded_height}: {} cycles",
                vm_state.cycle_count
            );
        }
    }

    #[test]
    fn parameters_in_memory_match_rust() {
        for log2_padded_height in MIN_LOG2_PADDED_HEIGHT..=MAX_LOG2_PADDED_HEIGHT {
            let mut library = Library::new();
            let derive = library.import(Box::new(DeriveStirFromStark { stark: stark() }));
            let code = triton_asm!(
                push {log2_padded_height} call {derive} halt {&library.all_imports()}
            );
            let mut vm_state = VMState::new(
                Program::new(&code),
                PublicInput::default(),
                NonDeterminism::default(),
            );
            vm_state.op_stack.stack = empty_stack();
            vm_state.run().unwrap();
            let pointer = *vm_state.op_stack.stack.last().unwrap();
            let expected = parameter_words(&stir_for(&stark(), log2_padded_height));
            let actual = (0..expected.len())
                .map(|i| vm_state.ram[&(pointer + bfe!(i as u64))])
                .collect_vec();
            assert_eq!(expected, actual);
        }
    }

    #[test]
    fn unsupported_padded_heights_are_rejected() {
        for log2_padded_height in [0, 7, 29, 32] {
            let mut library = Library::new();
            let derive = library.import(Box::new(DeriveStirFromStark { stark: stark() }));
            let code = triton_asm!(
                push {log2_padded_height} call {derive} halt {&library.all_imports()}
            );
            let mut vm_state = VMState::new(
                Program::new(&code),
                PublicInput::default(),
                NonDeterminism::default(),
            );
            vm_state.op_stack.stack = empty_stack();
            let err = vm_state.run().unwrap_err();
            let InstructionError::AssertionFailed(assertion) = err else {
                panic!("unexpected error: {err}");
            };
            assert_eq!(
                Some(DeriveStirFromStark::UNSUPPORTED_PADDED_HEIGHT),
                assertion.id
            );
        }
    }

    /// Change one word of Z, of A and of H of the first round, and check that
    /// the snippet rejects.
    #[test]
    fn wrong_hints_are_rejected() {
        let log2_padded_height = 12;
        let stir = stir_for(&stark(), log2_padded_height);
        let proof_stream = honest_proof_stream(&stir, 0);
        let (digests, postscript) =
            extract_nondeterministic_digests(&stir, &mut proof_stream.clone());
        let tokens = nondeterministic_tokens(&postscript);
        let map = ProofHints::new(&postscript);
        let n = postscript.rounds[0].quotient_set.len();
        let num_distinct = |round: usize| {
            let indices = postscript.rounds[round].folded_queried_indices();
            indices.unique().count().next_multiple_of(5)
        };

        // words are reversed in chunks of 5
        let token_index = |word: usize| word / 5 * 5 + 4 - word % 5;
        // a repeated index, two swapped indices, an index outside the domain
        let repeat = |t: &mut Vec<BFieldElement>| t[token_index(0)] = t[token_index(1)];
        let swap = |t: &mut Vec<BFieldElement>| t.swap(token_index(0), token_index(1));
        let outside = |t: &mut Vec<BFieldElement>| t[token_index(1)] = bfe!(1_u64 << 31);
        let modifications: [&TokenModification<'_>; 3] = [&repeat, &swap, &outside];
        for (word, modify) in modifications.into_iter().enumerate() {
            let error_id = StirVerify::WRONG_DISTINCT_INDICES;
            let mut tokens = tokens.clone();
            modify(&mut tokens);
            let err = run_tasm(
                log2_padded_height,
                &proof_stream,
                digests.clone(),
                tokens,
                map.clone(),
            )
            .unwrap_err();
            let InstructionError::AssertionFailed(assertion) = err else {
                panic!("word {word}: unexpected error: {err}");
            };
            assert_eq!(Some(error_id), assertion.id, "word {word}");
        }

        // a map without its entries, or with a wrong position
        let wrong_maps = [
            ProofHints {
                words: HashMap::new(),
                ..map.clone()
            },
            {
                let mut map = map.clone();
                let (&offset, _) = map.words.iter().find(|&(_, &k)| k == bfe!(1)).unwrap();
                map.words.insert(offset, bfe!(0));
                map
            },
        ];
        for wrong_map in wrong_maps {
            let err = run_tasm(
                log2_padded_height,
                &proof_stream,
                digests.clone(),
                tokens.clone(),
                wrong_map,
            )
            .unwrap_err();
            let InstructionError::AssertionFailed(assertion) = err else {
                panic!("wrong map: unexpected error: {err}");
            };
            assert_eq!(Some(StirVerify::WRONG_DISTINCT_INDICES), assertion.id);
        }

        // hints that leave page 0, or wrap around the field
        for address in [bfe!((1_u64 << 32) - map.len() + 1), bfe!(-1)] {
            let err = run_tasm_with_hints_at(
                log2_padded_height,
                &proof_stream,
                digests.clone(),
                tokens.clone(),
                map.clone(),
                Some(address),
            )
            .unwrap_err();
            let InstructionError::AssertionFailed(assertion) = err else {
                panic!("hints at {address}: unexpected error: {err}");
            };
            assert_eq!(Some(StirVerify::PROOF_HINTS_OUTSIDE_PAGE_0), assertion.id);
        }

        let token_index = |word: usize| num_distinct(0) + token_index(word);
        for (word, error_id) in [
            (0, StirVerify::WRONG_ZEROFIER),
            (3 * n - 1, StirVerify::WRONG_ZEROFIER),
            (3 * n, StirVerify::WRONG_INTERPOLANT),
            (6 * n - 2, StirVerify::WRONG_INTERPOLANT),
            (6 * n, StirVerify::WRONG_INTERPOLANT),
            (9 * n - 4, StirVerify::WRONG_INTERPOLANT),
        ] {
            let mut tokens = tokens.clone();
            tokens[token_index(word)] += bfe!(1);
            let err = run_tasm(
                log2_padded_height,
                &proof_stream,
                digests.clone(),
                tokens,
                map.clone(),
            )
            .unwrap_err();
            let InstructionError::AssertionFailed(assertion) = err else {
                panic!("word {word}: unexpected error: {err}");
            };
            assert_eq!(Some(error_id), assertion.id, "word {word}");
        }

        // the claims of round 2 follow the words of round 1
        let claims_start = num_distinct(0) + (9 * n - 3).next_multiple_of(5) + num_distinct(1);
        let num_leaves = postscript.rounds[1]
            .folded_queried_indices()
            .unique()
            .count();
        let hints_start = claims_start + (24 * num_leaves).next_multiple_of(5);
        let token_index = |word: usize| token_index(word) - num_distinct(0);
        for word in [
            claims_start + token_index(0),
            claims_start + token_index(3),
            claims_start + token_index(24 * num_leaves - 1),
            hints_start + token_index(0),
            hints_start + token_index(6 * n - 1),
        ] {
            let mut tokens = tokens.clone();
            tokens[word] += bfe!(1);
            let err = run_tasm(
                log2_padded_height,
                &proof_stream,
                digests.clone(),
                tokens,
                map.clone(),
            )
            .unwrap_err();
            let InstructionError::AssertionFailed(assertion) = err else {
                panic!("token {word}: unexpected error: {err}");
            };
            assert_eq!(
                Some(StirVerify::WRONG_CLAIMED_EVALUATION),
                assertion.id,
                "token {word}"
            );
        }
    }

    /// Modify one proof item, and check that Rust and tasm both reject the
    /// proof. The digests are those of the honest proof.
    #[test]
    fn modified_proofs_are_rejected_by_both_verifiers() {
        let log2_padded_height = 12;
        let stir = stir_for(&stark(), log2_padded_height);
        let honest = honest_proof_stream(&stir, 0);
        let (digests, postscript) = extract_nondeterministic_digests(&stir, &mut honest.clone());
        let tokens = nondeterministic_tokens(&postscript);
        let map = ProofHints::new(&postscript);

        let mut modifications: Vec<Box<ProofModification>> = vec![];
        modifications.push(Box::new(|ps: &mut ProofStream| {
            for item in &mut ps.items {
                if let ProofItem::StirResponse(r) = item {
                    r.queried_leafs[0][1] += xfe!(1);
                    return;
                }
            }
        }));
        modifications.push(Box::new(|ps: &mut ProofStream| {
            for item in ps.items.iter_mut().rev() {
                if let ProofItem::StirResponse(r) = item {
                    r.queried_leafs[2][3] += xfe!(1);
                    return;
                }
            }
        }));
        modifications.push(Box::new(|ps: &mut ProofStream| {
            for item in &mut ps.items {
                if let ProofItem::StirOutOfDomainValues(v) = item {
                    v[0] += xfe!(1);
                    return;
                }
            }
        }));
        modifications.push(Box::new(|ps: &mut ProofStream| {
            for item in &mut ps.items {
                if let ProofItem::StirOutOfDomainValues(v) = item {
                    v.push(xfe!(1));
                    return;
                }
            }
        }));
        modifications.push(Box::new(|ps: &mut ProofStream| {
            for item in &mut ps.items {
                if let ProofItem::StirResponse(r) = item {
                    r.queried_leafs.pop();
                    return;
                }
            }
        }));
        modifications.push(Box::new(|ps: &mut ProofStream| {
            for item in &mut ps.items {
                if let ProofItem::StirResponse(r) = item {
                    r.queried_leafs[0].pop();
                    return;
                }
            }
        }));
        modifications.push(Box::new(|ps: &mut ProofStream| {
            for item in &mut ps.items {
                if let ProofItem::Polynomial(p) = item {
                    let mut coefficients = p.coefficients().to_vec();
                    coefficients[0] += xfe!(1);
                    *p = Polynomial::new(coefficients);
                    return;
                }
            }
        }));
        modifications.push(Box::new(|ps: &mut ProofStream| {
            for item in &mut ps.items {
                if let ProofItem::Polynomial(p) = item {
                    let mut coefficients = p.coefficients().to_vec();
                    coefficients.resize(stir_for(&stark(), 12).final_degree() + 2, xfe!(1));
                    *p = Polynomial::new(coefficients);
                    return;
                }
            }
        }));

        for (i, modify) in modifications.iter().enumerate() {
            let mut proof_stream = honest.clone();
            modify(&mut proof_stream);
            let rust = stir.verify(&mut proof_stream.clone());
            assert!(rust.is_err(), "modification {i}: Rust accepts");
            let tasm = run_tasm(
                log2_padded_height,
                &proof_stream,
                digests.clone(),
                tokens.clone(),
                map.clone(),
            );
            assert!(tasm.is_err(), "modification {i}: tasm accepts");
        }
    }
}
