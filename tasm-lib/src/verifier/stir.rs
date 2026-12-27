//! The [STIR](Stir) low-degree test, verified in Triton assembly.
//!
//! [`DeriveStirFromStark`] puts the STIR parameters for a given padded height
//! into memory, and [`StirVerify`] verifies a STIR proof. The snippet reads
//! authentication paths from the non-deterministic digests, and
//! [`ProofHints`] from memory, both as produced by [`extract_nondeterminism`].
//! With honest hints, it accepts exactly the proofs that [`Stir::verify`]
//! accepts. It accepts a proof that [`Stir::verify`] rejects with probability
//! at most (2n + km)/|F_ext| per evaluation of Tip5 that the prover spends,
//! where n is the largest quotient set, m the largest number of revealed
//! leaves of one round, and k the folding factor. With honest hints, it
//! crashes on a proof that [`Stir::verify`] accepts only if the
//! degree-correction challenge ψ of a round satisfies ψ·w = 1 for a point w
//! that the next round reads, which has probability at most |L|/|F_ext| per
//! round for its domain L.

use std::collections::HashMap;

use itertools::Itertools;
use triton_vm::arithmetic_domain::ArithmeticDomain;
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
use twenty_first::math::traits::PrimitiveRootOfUnity;
use twenty_first::prelude::MerkleTreeInclusionProof;

use crate::arithmetic::xfe::mod_pow_u32::XfeModPowU32;
use crate::library::StaticAllocation;
use crate::memory::dyn_malloc::DynMalloc;
use crate::prelude::*;
use crate::verifier::plonk::air_inputs::AppendRegion;
use crate::verifier::plonk::air_inputs::record;
use crate::verifier::plonk::deferred::scalar;
use crate::verifier::sample_outside_base_field::SamplePointsOutsideBaseField;
use crate::verifier::sample_outside_base_field::SampleScalarOutsideBaseField;
use crate::verifier::vm_proof_iter::dequeue_next_as::DequeueNextAs;

/// The smallest log₂ of the padded height that the verifier accepts.
pub const MIN_LOG2_PADDED_HEIGHT: u32 = triton_vm::stark::MIN_LOG2_PADDED_HEIGHT;

/// The largest log₂ of the padded height that the verifier accepts. Equals
/// `triton_vm::stark::MAX_LOG2_PADDED_HEIGHT`, which is not public.
pub const MAX_LOG2_PADDED_HEIGHT: u32 = 28;

/// Word offsets into the parameters that [`DeriveStirFromStark`] writes.
pub mod param {
    pub const DOMAIN_LENGTH: usize = 0;
    pub const DOMAIN_OFFSET: usize = 1;
    pub const DOMAIN_GENERATOR: usize = 2;
    pub const NUM_FIRST_ROUND_QUERIES: usize = 3;
    pub const FINAL_NUM_QUERIES: usize = 4;
    pub const FINAL_DEGREE: usize = 5;
    pub const NUM_ROUNDS: usize = 6;
    /// An upper bound on [`ProofHints::len`](super::ProofHints::len).
    pub const MAX_HINTS_LEN: usize = 7;
    /// Followed by one pair `(in-domain queries, out-of-domain queries)` per
    /// full round.
    pub const ROUNDS: usize = 8;
}

/// The parameters of `stir`, as [`DeriveStirFromStark`] writes them to memory.
pub fn parameter_words(stir: &Stir) -> Vec<BFieldElement> {
    let folding_factor = stir.folding_factor();
    // Every Merkle tree has height at least 1; see `StirVerify`'s `merkle_loop`.
    let final_domain_len = stir.initial_domain().len() >> stir.round_queries().len();
    assert!(final_domain_len >= 2 * folding_factor);
    let domain = stir.initial_domain();
    // `StirVerify` folds with the powers of this k-th root of unity as
    // constants.
    assert_eq!(
        BFieldElement::primitive_root_of_unity(folding_factor as u64),
        Some(
            domain
                .generator()
                .mod_pow((domain.len() / folding_factor) as u64)
        ),
    );
    let mut words = vec![
        bfe!(domain.len() as u64),
        domain.offset(),
        domain.generator(),
        bfe!(stir.num_first_round_queries() as u64),
        bfe!(stir.final_num_in_domain_queries() as u64),
        bfe!(stir.final_degree() as u64),
        bfe!(stir.round_queries().len() as u64),
        bfe!(max_hints_len(stir)),
    ];
    for (in_domain, out_of_domain) in stir.round_queries() {
        words.push(bfe!(in_domain as u64));
        words.push(bfe!(out_of_domain as u64));
    }
    words
}

/// An upper bound on the number of words of [`ProofHints`] for `stir`: the
/// map, and the stream with at most one index and, after the first call, k
/// quotient values per query, 2 polynomials of n coefficients per full round,
/// with n ≤ t + s the size of the quotient set, and the polynomial of the
/// final round.
fn max_hints_len(stir: &Stir) -> u64 {
    // u64, not usize: on 32-bit targets, twice the domain length overflows
    let u = |x: usize| x as u64;
    let k = u(stir.folding_factor());
    let map_len = 2 * u(stir.initial_domain().len()) / k;
    let rounds = stir.round_queries();
    let calls = rounds
        .iter()
        .map(|&(t, _)| u(t))
        .chain([u(stir.final_num_in_domain_queries())])
        .collect_vec();
    let indices = calls.iter().sum::<u64>();
    let quotients = 3 * k * calls[1..].iter().sum::<u64>();
    let polynomials = 6 * rounds.iter().map(|&(t, s)| u(t) + u(s)).sum::<u64>();
    let last = 3 * (u(stir.final_degree()) + 1);
    map_len + indices + quotients + polynomials + last + 9
}

/// The STIR instance that `stark` uses for the given log₂ of the padded
/// height.
///
/// # Panics
///
/// Panics if `stark` does not always use STIR.
pub fn stir_for(stark: &Stark, log2_padded_height: u32) -> Stir {
    // Without a choice, `Stark::ldt` uses STIR.
    assert!(
        matches!(stark.ldt_choice, None | Some(LdtChoice::Stir)),
        "the tasm verifier supports STIR only"
    );
    stark.stir(1 << log2_padded_height).unwrap()
}

/// The digests that [`StirVerify`] reads from the non-deterministic digests
/// when verifying the STIR proof at the front of `proof_stream`, in order, and
/// the [`ProofHints`] it reads from memory.
///
/// Returns them together with the verifier's postscript, and advances
/// `proof_stream` past the STIR proof.
///
/// # Panics
///
/// Panics if the proof does not verify.
pub fn extract_nondeterminism(
    stir: &Stir,
    proof_stream: &mut ProofStream,
) -> (Vec<Digest>, ProofHints, Postscript) {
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
        })
        .collect_vec();

    let mut digests = vec![];
    for ((domain, folded_indices), response) in calls(&postscript).zip_eq(&responses) {
        let leaf_digests = response
            .queried_leafs
            .iter()
            .map(|leaf| Tip5::hash_varlen(&leaf.iter().flat_map(|x| x.coefficients).collect_vec()));
        let tree_height = (domain.len() / stir.folding_factor()).ilog2();
        let paths = MerkleTreeInclusionProof {
            tree_height,
            indexed_leafs: folded_indices.into_iter().zip(leaf_digests).collect(),
            authentication_structure: response.auth_structure.clone(),
        }
        .into_authentication_paths()
        .unwrap();
        digests.extend(paths.concat());
    }

    let hints = ProofHints::new(&postscript, &responses);
    (digests, hints, postscript)
}

/// Per call of the verifier's query processing, one per full round and one for
/// the final round: the domain and the distinct folded indices, in order of
/// first occurrence.
fn calls(postscript: &Postscript) -> impl Iterator<Item = (ArithmeticDomain, Vec<usize>)> + '_ {
    postscript
        .rounds
        .iter()
        .map(|r| (r.domain, r.folded_queried_indices().collect_vec()))
        .chain([(
            postscript.final_round.domain,
            postscript
                .final_round
                .folded_queried_indices()
                .collect_vec(),
        )])
}

/// The points x·ω^j, j < k, of the leaves with the given folded indices.
fn leaf_points(
    domain: ArithmeticDomain,
    folded_indices: &[usize],
    folding_factor: usize,
) -> Vec<BFieldElement> {
    let omega = domain
        .generator()
        .mod_pow((domain.len() / folding_factor) as u64);
    folded_indices
        .iter()
        .flat_map(|&f| {
            let x = domain.offset() * domain.generator().mod_pow(f as u64);
            (0..folding_factor as u64).map(move |j| x * omega.mod_pow(j))
        })
        .collect()
}

/// Add `weight` times the quotient (P - P(p))/(X - p) to `sum`, with P given by
/// its coefficients.
fn add_quotient(
    sum: &mut [XFieldElement],
    coefficients: &[XFieldElement],
    point: XFieldElement,
    weight: XFieldElement,
) {
    // synthetic division
    let mut quotient_coefficient = xfe!(0);
    for k in (1..coefficients.len()).rev() {
        quotient_coefficient = coefficients[k] + point * quotient_coefficient;
        sum[k - 1] += weight * quotient_coefficient;
    }
}

/// The coefficients of Σ (P - P(p_i))/(X - p_i), as many as P has.
fn sum_of_quotients(
    coefficients: &[XFieldElement],
    points: &[XFieldElement],
) -> Vec<XFieldElement> {
    let mut sum = vec![xfe!(0); coefficients.len()];
    for &p in points {
        add_quotient(&mut sum, coefficients, p, xfe!(1));
    }
    sum
}

/// The words of memory that [`StirVerify`] reads at `*proof_hints`: the *map*,
/// then the *stream*.
///
/// The map has `ProofHints::map_len` words, 2·L_0 with L_0 the folded length
/// of the first round: per round, with folded length L, the position k of every
/// distinct folded index f, in order of first occurrence, at offset `L + f`.
/// Since the folded lengths of the rounds are distinct powers of 2, the rounds
/// use disjoint parts of the map. Only the queried offsets are set.
///
/// The stream follows the map. Per round, the distinct folded indices f_u, in
/// order of first occurrence; after the first round, the values
/// q = (g(w) - A(w))/Z(w) of the quotient at the k points w = x_u·ω^j of every
/// leaf u, where A interpolates the answers on the previous quotient set G and
/// Z = ∏_{p ∈ G} (X - p); after each full round, the n coefficients of A, and
/// the n coefficients of
///
///   M = Σ_{p ∈ G} (A - a_p)/(X - p) + Σ_w (A - A(w) + q_w (Z - Z(w)))/(X - w),
///
/// with w ranging over the points of the next round's leaves; after the final
/// round, the coefficients of Σ (P - P(p))/(X - p), as many as the final
/// polynomial P has, with p ranging over the final round's points x_u^k.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ProofHints {
    map_len: u64,
    map: HashMap<u64, BFieldElement>,
    stream: Vec<BFieldElement>,
}

impl ProofHints {
    /// The hints for the given postscript of [`Stir::verify`] and the
    /// responses of the proof.
    fn new(postscript: &Postscript, responses: &[StirResponse]) -> Self {
        let folding_factor = postscript.final_round.folding_factor;
        let calls = calls(postscript).collect_vec();
        let map_len = 2 * (calls[0].0.len() / folding_factor) as u64;
        let mut map = HashMap::new();
        for (domain, indices) in &calls {
            let base = (domain.len() / folding_factor) as u64;
            for (k, &f) in indices.iter().enumerate() {
                map.insert(base + f as u64, bfe!(k as u64));
            }
        }

        // A and Z of every full round
        let polynomials = postscript
            .rounds
            .iter()
            .map(|round| {
                let n = round.quotient_set.len();
                let mut a = Polynomial::interpolate(&round.quotient_set, &round.quotient_answers)
                    .coefficients()
                    .to_vec();
                a.resize(n, xfe!(0));
                let mut z = Polynomial::zerofier(&round.quotient_set)
                    .coefficients()
                    .to_vec();
                z.resize(n + 1, xfe!(0));
                (a, z)
            })
            .collect_vec();

        // the points and quotient values of every call after the first
        let quotients = (1..calls.len())
            .map(|k| {
                let (a, z) = &polynomials[k - 1];
                let (a, z) = (Polynomial::new(a.clone()), Polynomial::new(z.clone()));
                let (domain, indices) = &calls[k];
                let values = responses[k].queried_leafs.iter().flatten();
                leaf_points(*domain, indices, folding_factor)
                    .into_iter()
                    .zip_eq(values)
                    .map(|(w, &g)| {
                        let a_w: XFieldElement = a.evaluate(w);
                        let z_w: XFieldElement = z.evaluate(w);
                        (w, (g - a_w) / z_w)
                    })
                    .collect_vec()
            })
            .collect_vec();

        let words =
            |elements: &[XFieldElement]| elements.iter().flat_map(|x| x.coefficients).collect_vec();
        let mut stream = vec![];
        for (k, (_, indices)) in calls.iter().enumerate() {
            stream.extend(indices.iter().map(|&f| bfe!(f as u64)));
            if k > 0 {
                let values = quotients[k - 1].iter().map(|&(_, q)| q).collect_vec();
                stream.extend(words(&values));
            }
            if let Some(round) = postscript.rounds.get(k) {
                let (a, z) = &polynomials[k];
                let mut m = sum_of_quotients(a, &round.quotient_set);
                for &(w, q) in &quotients[k] {
                    add_quotient(&mut m, a, w.lift(), xfe!(1));
                    add_quotient(&mut m, z, w.lift(), q);
                }
                stream.extend(words(a));
                stream.extend(words(&m[..a.len()]));
            }
        }
        let final_round = &postscript.final_round;
        let (domain, indices) = &calls[calls.len() - 1];
        let points = indices
            .iter()
            .map(|&f| {
                (domain.offset() * domain.generator().mod_pow(f as u64))
                    .mod_pow(folding_factor as u64)
                    .lift()
            })
            .collect_vec();
        let polynomial = final_round.polynomial.coefficients();
        stream.extend(words(&sum_of_quotients(polynomial, &points)));

        Self {
            map_len,
            map,
            stream,
        }
    }

    /// The number of words of the map and the stream.
    pub fn len(&self) -> u64 {
        self.map_len + self.stream.len() as u64
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Write the hints to memory at `address`, and return the first address
    /// after them. They must lie in page 0, which [`StirVerify`] checks.
    pub fn write_to_memory(
        &self,
        memory: &mut HashMap<BFieldElement, BFieldElement>,
        address: BFieldElement,
    ) -> BFieldElement {
        for (&offset, &word) in &self.map {
            memory.insert(address + bfe!(offset), word);
        }
        let stream = address + bfe!(self.map_len);
        for (i, &word) in self.stream.iter().enumerate() {
            memory.insert(stream + bfe!(i as u64), word);
        }
        address + bfe!(self.len())
    }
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
            // Without a choice, `Stark::ldt` uses STIR.
            assert!(matches!(
                self.stark.ldt_choice,
                None | Some(LdtChoice::Stir)
            ));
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
/// BEFORE: _ *vm_proof_iter *stir_parameters *proof_hints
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
/// In place of the quotients of the revealed values, the snippet reads their
/// values q_w from the [`ProofHints`], together with the interpolant A of
/// each quotient set and the polynomials of the final round. After the last
/// challenge, it absorbs the hints into the sponge and squeezes γ. For every
/// full round, with quotient set G, answers a_p, and w ranging over the points
/// of the next round's leaves with values g(w), it then checks
///
///   Σ_{p ∈ G} (A(γ) - a_p)/(γ - p) + Σ_w (A(γ) + q_w Z(γ) - g(w))/(γ - w)
///     = M(γ),
///
/// with Z(γ) = ∏_{p ∈ G} (γ - p) and M from the hints. As a rational function
/// of γ, the left side has a pole at p unless A(p) = a_p, and at w unless
/// q_w = (g(w) - A(w))/Z(w). Clearing the denominators, a wrong hint passes
/// with probability at most (2|G| + |W|)/|F_ext|.
///
/// The answers a_p of the revealed leaves enter no check before γ. The
/// snippet therefore folds the leaves only after squeezing γ, in one pass per
/// round that also evaluates the sums over w, with the intermediate values on
/// the stack.
///
/// The folding factor k is a compile-time parameter, a power of 2 of at least
/// 4; [`stir_verify_for`] picks the one of a [`Stark`]. The parameters in
/// memory must be those of a STIR instance with the same folding factor.
#[derive(Debug, Clone, Copy, Default)]
pub struct StirVerify<const FOLDING_FACTOR: usize> {
    /// Whether the snippet defers the arithmetic after γ to the PLONK
    /// circuit, see [`deferred`](super::plonk::deferred): instead of the
    /// checks, it writes their inputs as regions of the record whose address
    /// is a fourth argument, and the binding words of the record. Every
    /// other check is the same.
    pub defer: bool,
}

/// The [`StirVerify`] for the folding factor of `stark`.
///
/// # Panics
///
/// Panics if `stark` does not always use STIR, or if its folding factor is not
/// one of 4, 8, 16, 32.
pub fn stir_verify_for(stark: &Stark) -> Box<dyn BasicSnippet> {
    stir_verify_for_mode(stark, false)
}

/// The [`StirVerify`] for the folding factor of `stark`, deferring if
/// `defer`.
///
/// # Panics
///
/// As [`stir_verify_for`].
pub fn stir_verify_for_mode(stark: &Stark, defer: bool) -> Box<dyn BasicSnippet> {
    // Without a choice, `Stark::ldt` uses STIR.
    assert!(
        matches!(stark.ldt_choice, None | Some(LdtChoice::Stir)),
        "the tasm verifier supports STIR only"
    );
    // The folding factor does not depend on the padded height.
    let stir = (MIN_LOG2_PADDED_HEIGHT..=MAX_LOG2_PADDED_HEIGHT)
        .find_map(|h| stark.stir(1 << h).ok())
        .expect("the STARK has STIR parameters for some padded height");
    match stir.folding_factor() {
        4 => Box::new(StirVerify::<4> { defer }),
        8 => Box::new(StirVerify::<8> { defer }),
        16 => Box::new(StirVerify::<16> { defer }),
        32 => Box::new(StirVerify::<32> { defer }),
        k => panic!("the tasm verifier does not support folding factor {k}"),
    }
}

impl<const FOLDING_FACTOR: usize> StirVerify<FOLDING_FACTOR> {
    const LOG2_FOLDING_FACTOR: u32 = {
        assert!(FOLDING_FACTOR >= 4 && FOLDING_FACTOR.is_power_of_two());
        FOLDING_FACTOR.ilog2()
    };
    /// The words of the values of a revealed leaf.
    pub const LEAF_WORDS: usize = 3 * FOLDING_FACTOR;
    /// The words of a revealed leaf in a `StirResponse`: its size indicator,
    /// its length, and its values.
    pub const LEAF_STRIDE: usize = Self::LEAF_WORDS + 2;

    pub const WRONG_NUM_OUT_OF_DOMAIN_VALUES: i128 = 681;
    pub const WRONG_NUM_REVEALED_LEAVES: i128 = 682;
    pub const WRONG_LEAF_SIZE_INDICATOR: i128 = 683;
    pub const WRONG_LEAF_LENGTH: i128 = 684;
    pub const FINAL_POLYNOMIAL_DEGREE_TOO_HIGH: i128 = 685;
    pub const FINAL_EVALUATION_MISMATCH: i128 = 686;
    pub const WRONG_QUOTIENT_HINTS: i128 = 689;
    pub const WRONG_DISTINCT_INDICES: i128 = 690;
    pub const PROOF_HINTS_OUTSIDE_PAGE_0: i128 = 691;
    pub const WRONG_RESPONSE_ENCODING: i128 = 692;
    pub const WRONG_MERKLE_ROOT: i128 = 693;

    /// An upper bound on the number of leaves, and of digests, of a
    /// `StirResponse`, small enough that their sizes do not wrap around.
    const MAX_RESPONSE_LEN: u32 = 1 << 22;

    /// The regions of one dynamically allocated page that hold the
    /// intermediate results. Each region holds at most `2^26` words.
    const REGION_SHIFT: u32 = 26;
    /// Per call of `process_queries`, appended: the records of the leaves.
    const R_POINTS: u32 = 2;
    const R_OOD_NODES: u32 = 5;
    /// Per call: *leaf, *u, *u_end, L, root; 16 words each.
    const R_MERKLE_CALLS: u32 = 6;
    /// Per call: count, *records, *values, *q, ω^-1, alpha, alpha^k; 16
    /// words each.
    const R_CALLS: u32 = 7;
    /// Per full round: num_ood, *ood, n, *A, *M, ψ.
    const R_ROUNDS: u32 = 8;
}

impl<const FOLDING_FACTOR: usize> BasicSnippet for StirVerify<FOLDING_FACTOR> {
    fn parameters(&self) -> Vec<(DataType, String)> {
        vec![
            (DataType::VoidPointer, "*vm_proof_iter".to_owned()),
            (DataType::VoidPointer, "*stir_parameters".to_owned()),
            (DataType::VoidPointer, "*proof_hints".to_owned()),
        ]
        .into_iter()
        .chain(
            self.defer
                .then(|| (DataType::VoidPointer, "*record".to_owned())),
        )
        .collect()
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        let element = DataType::Tuple(vec![DataType::U32, DataType::Xfe]);
        vec![(
            DataType::List(Box::new(element)),
            "*revealed_indices_and_values".to_owned(),
        )]
    }

    fn entrypoint(&self) -> String {
        let defer = if self.defer { "_deferring" } else { "" };
        format!("tasmlib_verifier_stir_verify_k{FOLDING_FACTOR}{defer}")
    }

    fn code(&self, library: &mut Library) -> Vec<LabelledInstruction> {
        let log2_folding_factor = Self::LOG2_FOLDING_FACTOR;
        let leaf_words = Self::LEAF_WORDS;
        let leaf_stride = Self::LEAF_STRIDE;
        let ep = self.entrypoint();
        let label = |name: &str| format!("{ep}_{name}");

        let dyn_malloc = library.import(Box::new(DynMalloc));
        let sample_scalar_one =
            library.import(Box::new(SampleScalarOutsideBaseField { log2_power: 0 }));
        let xfe_pow = library.import(Box::new(XfeModPowU32));
        let sample_points = library.import(Box::new(SamplePointsOutsideBaseField));
        let dequeue = |library: &mut Library, proof_item| {
            library.import(Box::new(DequeueNextAs { proof_item }))
        };
        let next_merkle_root = dequeue(library, ProofItemVariant::MerkleRoot);
        let next_ood_values = dequeue(library, ProofItemVariant::StirOutOfDomainValues);
        let next_polynomial = dequeue(library, ProofItemVariant::Polynomial);

        // state
        let mut alloc = |n| library.kmalloc(n);
        let v_params = alloc(1);
        let v_iter = alloc(1);
        let v_scratch = alloc(1);
        let v_map = alloc(1);
        let v_out = alloc(1);
        let v_out_done = alloc(1);
        let v_has_pre = alloc(1);
        let v_dom_len = alloc(1);
        let v_dom_off = alloc(1);
        let v_dom_gen = alloc(1);
        let v_round_ptr = alloc(1);
        let v_root = alloc(Digest::LEN as u32);
        let v_cur_root = alloc(Digest::LEN as u32);
        let v_alpha = alloc(3);
        let v_ood_points = alloc(1);
        let v_ood_values = alloc(1);
        let v_t = alloc(1);
        let v_index_mask = alloc(1);
        let v_out_cursor = alloc(1);
        let v_leafs = alloc(1);
        let v_folded_len = alloc(1);
        let v_mask = alloc(1);
        let v_omega = alloc(1);
        let v_count = alloc(1);
        let v_ak = alloc(3);
        let v_o = alloc(3);
        let v_num_ood = alloc(1);
        let v_n = alloc(1);
        let v_poly = alloc(1);
        // the degree correction of the previous round: ψ, ψ^(n+1), n + 1,
        // and ω^-(n+1)
        let v_psi = alloc(3);
        let v_pp = alloc(3);
        let v_e1 = alloc(1);
        let v_nu = alloc(1);
        // the stream of the proof hints: its start, and the next word to read
        let v_stream = alloc(1);
        let v_cursor = alloc(1);
        // per call of `process_queries`: the distinct indices, and the
        // quotient values
        let v_upos = alloc(1);
        let v_q = alloc(1);
        // the records of the current call, and the count of the previous one
        let v_ybase = alloc(1);
        let v_prev_count = alloc(1);
        let v_oodbase = alloc(1);
        // the number of calls and of full rounds so far
        let v_k = alloc(1);
        let v_rho = alloc(1);
        // the final checks: gamma, gamma^k, k gamma^(k-1); of the current
        // call, A(gamma), N and Z; of the previous round, N, -Z, A(gamma) and
        // M(gamma); and the sums of the leaves of the current call
        let v_hf = alloc(1);
        let v_call = alloc(1);
        let v_rec = alloc(1);
        let v_gamma = alloc(3);
        let v_gk = alloc(3);
        let v_ck = alloc(3);
        let v_ag = alloc(3);
        let v_nacc = alloc(3);
        let v_zacc = alloc(3);
        let v_pn = alloc(3);
        let v_pnz = alloc(3);
        let v_pa = alloc(3);
        let v_pm = alloc(3);
        let v_w = alloc(3);
        let v_sw = alloc(3);
        // deferring: the record, and the exponent of the leaf records' third
        // word, n + 1 of the previous round, 0 in the first call
        let v_record = alloc(1);
        let v_path = alloc(1);
        let v_xexp = alloc(1);

        let ld = |a: &StaticAllocation| triton_asm!(push {a.read_address()} read_mem {a.num_words()} pop 1);
        let st = |a: &StaticAllocation| triton_asm!(push {a.write_address()} write_mem {a.num_words()} pop 1);
        let region = |r: u32| {
            let offset = u64::from(r) << Self::REGION_SHIFT;
            triton_asm!(push {v_scratch.read_address()} read_mem 1 pop 1 addi {offset})
        };
        let neg = triton_asm!(push -1 xb_mul);
        let pow_k = (0..log2_folding_factor)
            .flat_map(|_| triton_asm!(dup 0 mul))
            .collect_vec();
        let xx_pow_k = (0..log2_folding_factor)
            .flat_map(|_| triton_asm!(dup 2 dup 2 dup 2 xx_mul))
            .collect_vec();
        let xfe_eq = triton_asm!(pick 3 eq place 4 pick 2 eq place 3 eq mul mul);
        // _ -> _ [field] of the record at the address in `a`
        let field_of = |a: &StaticAllocation, offset: usize| triton_asm!({&ld(a)} addi {offset} read_mem 1 pop 1);

        // _ [4] *v -> _ [4]: absorb the 3k words of the leaf at *v, padded
        // as `hash_varlen` pads. The last 3k mod 10 words and the padding
        // are absorbed from the stack.
        let rate = triton_vm::twenty_first::prelude::tip5::RATE;
        let tail_len = leaf_words % rate;
        let mut leaf_hash = vec![triton_asm!(sponge_absorb_mem); leaf_words / rate].concat();
        leaf_hash.extend(vec![triton_asm!(push 0); rate - tail_len - 1].concat());
        leaf_hash.extend(triton_asm!(push 1 pick {rate - tail_len}));
        if tail_len > 0 {
            leaf_hash.extend(triton_asm!(addi {tail_len - 1}));
            for n in (0..tail_len.div_ceil(5)).map(|i| (tail_len - 5 * i).min(5)) {
                leaf_hash.extend(triton_asm!(read_mem { n }));
            }
        }
        leaf_hash.extend(triton_asm!(pop 1 sponge_absorb));

        let round_loop = label("round_loop");
        let process_queries = label("process_queries");
        let sample_loop = label("sample_loop");
        let sample_loop_out = label("sample_loop_out");
        let accept = label("accept");
        let accept_out = label("accept_out");
        let init_output = label("init_output");
        let unique_loop = label("unique_loop");
        let collect_ood = label("collect_ood");
        let collect_ood_loop = label("collect_ood_loop");
        let append_ood = label("append_ood");
        let precompute = label("precompute");
        let final_round = label("final_round");
        let merkle_loop = label("merkle_loop");
        let merkle_leaf_loop = label("merkle_leaf_loop");
        let merkle_traverse = label("merkle_traverse");
        let dequeue_response = label("dequeue_response");
        let finish = label("finish");
        let sample_gamma = label("sample_gamma");
        let gamma_ood_loop = label("gamma_ood_loop");
        let absorb_loop = label("absorb_loop");
        let horner = label("horner");
        let horner_loop = label("horner_loop");
        let call_loop = label("call_loop");
        let round_a = label("round_a");
        let final_a = label("final_a");
        let plain_leaves = label("plain_leaves");
        let plain_leaf_loop = label("plain_leaf_loop");
        let quotiented_leaves = label("quotiented_leaves");
        let quotiented_leaf_loop = label("quotiented_leaf_loop");
        let sw_loop = label("sw_loop");
        let nodes = label("nodes");
        let node_loop = label("node_loop");
        let check_prev = label("check_prev");
        let check_final = label("check_final");
        let close_round = label("close_round");
        let ood_loop = label("ood_loop");
        let finish_deferred = label("finish_deferred");
        let defer_calls = label("defer_calls");
        let defer_round_t = label("defer_round_t");
        let defer_q = label("defer_q");
        let defer_rounds = label("defer_rounds");
        // Without deferral, the code that calls it is built but dropped.
        let append_region = if self.defer {
            library.import(Box::new(AppendRegion))
        } else {
            "unused_append_region".to_string()
        };
        let finish_call = if self.defer {
            triton_asm!(call { finish_deferred })
        } else {
            triton_asm!(call { finish })
        };

        let store_record = if self.defer { st(&v_record) } else { vec![] };

        let read_param =
            |offset: usize| triton_asm!({&ld(&v_params)} addi {offset} read_mem 1 pop 1);

        // A record of a revealed leaf, in `R_POINTS`: its root x, y = x^k,
        // and b = A(γ) - a, with a its folded answer and A the polynomial
        // that the answers of its call must agree with, written by the end
        // pass.
        const RECORD: usize = 5;

        // The fold of a leaf, the evaluation at alpha of the polynomial of
        // degree less than k that takes the values v_j at z_j = x·ω^j, is
        // c Σ v_j z_j/(alpha - z_j) with c = (alpha^k/x^k - 1)/k: the
        // Lagrange basis polynomial of z_j for the zerofier X^k - x^k is
        // (X^k - x^k) z_j / (k x^k (X - z_j)). If alpha = z_j, `x_invert`
        // crashes the VM; alpha is uniform in the extension field.
        // The steps walk the leaf backwards, from j = k - 1, with ωi = ω^-1.
        // They carry y = -z_j, which saves a negation per step.
        // _ [alpha] ωi *p y [F] -> _ [alpha] ωi *p' y' [F - v_j z_j/(alpha - z_j)]
        let fold_step = triton_asm!(
            dup 8 dup 8 dup 8
            dup 6 add x_invert
            dup 6 xb_mul
            pick 7 read_mem 3 place 10
            xx_mul xx_add
            pick 3 dup 5 mul place 3
        );
        let fold_steps = vec![fold_step; FOLDING_FACTOR].concat();
        // For a leaf with values f_j and quotient values q_j at z_j, and Z
        // the zerofier of the previous quotient set:
        // The steps carry y = -z_j.
        // _ [γ] [-Z] ωi *pq *pf y [W] -> _ … [W + (f_j - Z q_j)/(γ - z_j)]
        let w_step = triton_asm!(
            dup 12 dup 12 dup 12
            dup 6 add x_invert
            pick 8 read_mem 3 place 11
            dup 15 dup 15 dup 15 xx_mul
            pick 10 read_mem 3 place 13
            xx_add xx_mul xx_add
            pick 3 dup 6 mul place 3
        );
        let w_steps = vec![w_step; FOLDING_FACTOR].concat();
        // _ … *v x -> _ … [F], F = Σ v_j z_j/(alpha - z_j) for the leaf with
        // values at *v and root x; with x on top, alpha's first word is at
        // depth `a` and ωi at depth `o`.
        let fold = |a: usize, o: usize| {
            triton_asm!(
                dup {a + 2} dup {a + 2} dup {a + 2}
                dup {o + 3}
                // _ … *v x [alpha] ωi
                dup 5 addi {leaf_words - 1}
                pick 5 dup 2 mul push -1 mul
                push 0 push 0 push 0
                {&fold_steps}
                place 9 place 9 place 9 pop 5 pop 2
                push -1 xb_mul
            )
        };
        // The fold of a leaf of the previous round's degree-corrected word
        // f = q·(1 - (ψX)^(n+1))/(1 - ψX), with quotient values q_j at
        // z_j = x·ω^j: F = Σ q_j (1 - c_j) ω^j / ((a - ω^j)(1 - s ω^j)), with
        // a = alpha/x, s = ψx and c_j = ψ^(n+1) z_j^(n+1), so that
        // z_j/(alpha - z_j) = ω^j/(a - ω^j). The powers ω^j are constants.
        // If a = ω^j or s ω^j = 1, `x_invert` crashes the VM. The steps walk
        // the leaf backwards, from j = k - 1, and c_(j-1) = c_j ν with
        // ν = ω^-(n+1).
        // _ … [a] [s] ν [c] *p [F] -> _ … [a] [s] ν [c'] *p' [F']
        let omega = BFieldElement::primitive_root_of_unity(FOLDING_FACTOR as u64).unwrap();
        let dc_steps = (0..FOLDING_FACTOR)
            .rev()
            .flat_map(|j| {
                let w = omega.mod_pow(j as u64);
                let next_c = if j > 0 {
                    triton_asm!(pick 6 pick 6 pick 6 dup 7 xb_mul place 6 place 6 place 6)
                } else {
                    vec![]
                };
                triton_asm!(
                    dup 13 dup 13 dup 13 push {-w} add
                    dup 13 dup 13 dup 13 push {-w} xb_mul push 1 add
                    xx_mul x_invert
                    dup 9 dup 9 dup 9 push -1 xb_mul push 1 add
                    xx_mul push {w} xb_mul
                    pick 6 read_mem 3 place 9
                    xx_mul xx_add
                    {&next_c}
                )
            })
            .collect_vec();
        // _ … *v x -> _ … [F], for the leaf with quotient values at *v and
        // root x; with x on top, alpha's first word is at depth `a`.
        let fold_dc = |a: usize| {
            triton_asm!(
                dup 0 invert dup {a + 3} dup {a + 3} dup {a + 3} pick 3 xb_mul
                {&ld(&v_psi)} dup 6 xb_mul
                {&ld(&v_nu)}
                {&ld(&v_e1)} dup 8 push {omega.inverse()} mul pow
                {&ld(&v_pp)} pick 3 xb_mul
                dup 11 addi {leaf_words - 1}
                push 0 push 0 push 0
                {&dc_steps}
                place 15 place 15 place 15 pop 5 pop 5 pop 3
            )
        };
        // _ … [F] -> _ …: store b = A(γ) - c F at *rec + 2, with
        // c = (alpha^k/y - 1)/k; with F on top, *rec is at depth `r` and the
        // first word of alpha^k at depth `ak`.
        let inv_k = BFieldElement::new(FOLDING_FACTOR as u64).inverse();
        let answer = |r: usize, ak: usize| {
            triton_asm!(
                dup {r} addi 1 read_mem 1 pop 1 invert
                dup {ak + 3} dup {ak + 3} dup {ak + 3}
                pick 3 xb_mul
                push -1 add push {inv_k} xb_mul
                xx_mul
                push -1 xb_mul {&ld(&v_ag)} xx_add
                dup {r} addi 2 write_mem 3 pop 1
            )
        };
        // _ *rec x -> _ *rec': the record of the leaf, x and x^k, or,
        // deferring, as `deferred::LEAF_RECORD` says
        let leaf_record = if self.defer {
            triton_asm!(
                push 0 push 1
                {&ld(&v_xexp)} dup 3 push {omega.inverse()} mul pow
                dup 3 {&pow_k}
                pick 4
                pick 5
                write_mem 5
            )
        } else {
            triton_asm!(
                dup 0 {&pow_k} pick 1
                pick 2
                write_mem 2 addi {RECORD - 2}
            )
        };
        // _ *end *leaf *upos *rec, each pointer advanced by its stride
        let unique_loop_code = triton_asm!(
            {unique_loop}:
                dup 3 dup 3 eq skiz return
                dup 2 addi 1 read_mem 2 pop 1
                push {leaf_words + 1} eq assert error_id {Self::WRONG_LEAF_SIZE_INDICATOR}
                push {FOLDING_FACTOR} eq assert error_id {Self::WRONG_LEAF_LENGTH}
                // root of the query: x = offset · generator^f
                pick 1 read_mem 1 addi 2 place 2
                {&ld(&v_dom_gen)} pow {&ld(&v_dom_off)} mul
                {&leaf_record}
                pick 2 addi {leaf_stride} place 2
                recurse
        );
        // _ *u map_L mask rem m -> _ *u map_L mask 0 m'
        // Squeeze 10 words at a time; accept each that is not -1 while
        // indices remain, as `SampleIndices` does.
        let sample_loop_for = |output: bool| {
            let accept = if output { &accept_out } else { &accept };
            let element = triton_asm!(
                pick 5 dup 2 dup 1 addi 1 mul
                skiz call {accept}
                pop 1
            );
            let elements = (0..triton_vm::twenty_first::prelude::tip5::RATE)
                .flat_map(|_| element.clone())
                .collect_vec();
            triton_asm!(
                dup 1 push 0 eq skiz return
                sponge_squeeze
                pick 14 pick 14 pick 14 pick 14 pick 14
                {&elements}
                recurse
            )
        };
        // _ *u map_L mask rem m prn -> _ *u map_L mask (rem - 1) m' 0
        let accept_for = |output: bool| {
            let index = if output {
                triton_asm!(
                    // _ *u map_L mask rem m idx f pos
                    // the value of the index: position j = idx / L of the
                    // leaf at the position, at *leafs + stride·pos + 3 + 3 j
                    dup 0 push {leaf_stride} mul {&ld(&v_leafs)} add addi 5
                    {&ld(&v_folded_len)} dup 4 div_mod pop 1
                    push 3 mul add read_mem 3 pop 1
                    // _ *u map_L mask rem m idx f pos [value]
                    dup 5 place 3
                    {&ld(&v_out_cursor)} dup 0 addi 4 {&st(&v_out_cursor)}
                    write_mem 4 pop 1
                )
            } else {
                vec![]
            };
            triton_asm!(
                split pick 1 pop 1 {&ld(&v_index_mask)} and
                dup 0 dup 4 and
                // _ *u map_L mask rem m idx f
                dup 0 dup 6 add read_mem 1 pop 1
                dup 0 dup 8 add read_mem 1 pop 1
                // _ *u map_L mask rem m idx f pos u_pos
                dup 2 eq assert error_id {Self::WRONG_DISTINCT_INDICES}
                {&index}
                pick 2 pick 2 pop 2
                // _ *u map_L mask rem m pos
                dup 1 addi 2 dup 1 lt
                assert error_id {Self::WRONG_DISTINCT_INDICES}
                dup 1 addi 1 eq add
                pick 1 addi -1 place 1
                push 0
                return
            )
        };
        let set_xexp = if self.defer {
            triton_asm!({&ld(&v_n)} addi 1 {&ld(&v_has_pre)} mul {&st(&v_xexp)})
        } else {
            vec![]
        };
        let part_0 = triton_asm!(
            // BEFORE: _ *vm_proof_iter *stir_parameters *proof_hints
            // AFTER:  _ *revealed_indices_and_values
            {ep}:
                {&store_record}
                {&st(&v_map)}
                {&st(&v_params)}
                {&st(&v_iter)}
                call {dyn_malloc} {&st(&v_scratch)}
                call {dyn_malloc} {&st(&v_out)}
                push 0 {&st(&v_out_done)}
                push 0 {&st(&v_has_pre)}
                push 0 {&st(&v_num_ood)}
                push 0 {&st(&v_k)}
                push 0 {&st(&v_rho)}
                push 0 {&st(&v_prev_count)}
                {&region(Self::R_POINTS)} {&st(&v_ybase)}
                {&region(Self::R_OOD_NODES)} {&st(&v_oodbase)}
                {&read_param(param::DOMAIN_LENGTH)} {&st(&v_dom_len)}

                // The proof hints, at most `MAX_HINTS_LEN` words, lie in
                // page 0, which the snippet never writes.
                {&ld(&v_map)} split pick 1 push 0 eq
                assert error_id {Self::PROOF_HINTS_OUTSIDE_PAGE_0}
                {&read_param(param::MAX_HINTS_LEN)} add
                split pop 1 push 0 eq
                assert error_id {Self::PROOF_HINTS_OUTSIDE_PAGE_0}
                {&ld(&v_map)} {&ld(&v_dom_len)} push {FOLDING_FACTOR / 2} swap 1 div_mod pop 1 add
                dup 0 {&st(&v_stream)} {&st(&v_cursor)}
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
                {&finish_call}

                {&ld(&v_k)} push 0
                call {merkle_loop}
                pop 2

                {&ld(&v_out)}
                return

            // _ rounds_left
            {round_loop}:
                dup 0 push 0 eq skiz return

                call {sample_scalar_one} {&st(&v_alpha)}
                {&ld(&v_alpha)} {&xx_pow_k} {&st(&v_ak)}
                {&ld(&v_iter)} call {next_merkle_root}
                addi {Digest::LEN - 1} read_mem {Digest::LEN} pop 1
                {&st(&v_cur_root)}

                {&ld(&v_round_ptr)} addi 1 read_mem 1 pop 1
                call {sample_points} {&st(&v_ood_points)}

                {&ld(&v_iter)} call {next_ood_values}
                dup 0 read_mem 1 pop 1
                {&ld(&v_round_ptr)} addi 1 read_mem 1 pop 1
                eq assert error_id {Self::WRONG_NUM_OUT_OF_DOMAIN_VALUES}
                {&st(&v_ood_values)}

                {&ld(&v_round_ptr)} read_mem 1 pop 1
                call {process_queries}

                call {collect_ood}
                call {sample_scalar_one} {&st(&v_psi)}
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
                {&st(&v_t)}
                call {dequeue_response} {&st(&v_leafs)}

                // the records of this call follow those of the previous one
                {&ld(&v_ybase)} {&ld(&v_prev_count)} push {RECORD} mul add {&st(&v_ybase)}

                {&ld(&v_dom_len)} push {FOLDING_FACTOR} swap 1 div_mod pop 1
                dup 0 {&st(&v_folded_len)}
                dup 0 addi -1 {&st(&v_mask)}
                pop 1
                {&ld(&v_folded_len)} {&ld(&v_dom_gen)} pow {&st(&v_omega)}
                // The distinct folded indices, in order of first occurrence,
                // are in the stream of the proof hints. There is one per
                // revealed leaf.
                {&ld(&v_leafs)} read_mem 1 pop 1 {&st(&v_count)}
                {&ld(&v_cursor)} dup 0 {&st(&v_upos)}
                {&ld(&v_count)} add {&st(&v_cursor)}

                // Sample the t indices, as `SampleIndices` does, and check that
                // the u_k are exactly the distinct folded indices f, in order
                // of first occurrence. The position of f is map[f], a word of
                // the initial memory, with u_position = f. The map of a round
                // with folded length L lives at *proof_hints + L; see
                // `ProofHints`. Positions occur in order: each is at most
                // 1 + the largest so far, and the largest ends up 1 less than
                // the count. Since map is a function, a repeated u_k would
                // leave all but one of its positions unreachable.
                // In the first call, also write the revealed indices and
                // values to the output.
                {&ld(&v_dom_len)} addi -1 {&st(&v_index_mask)}
                {&ld(&v_out_done)} push 0 eq skiz call {init_output}
                {&ld(&v_upos)} {&ld(&v_map)} {&ld(&v_folded_len)} add {&ld(&v_mask)}
                {&ld(&v_t)} push -1
                {&ld(&v_out_done)} skiz call {sample_loop}
                {&ld(&v_out_done)} push 0 eq skiz call {sample_loop_out}
                place 4 pop 4
                addi 1 {&ld(&v_count)}
                eq assert error_id {Self::WRONG_NUM_REVEALED_LEAVES}
                push 1 {&st(&v_out_done)}

                // After the first round, the k quotient values of every leaf
                // follow.
                {&ld(&v_cursor)} {&st(&v_q)}
                {&ld(&v_cursor)} {&ld(&v_count)} push {leaf_words} mul {&ld(&v_has_pre)} mul add
                {&st(&v_cursor)}

                // record the Merkle authentication of the leaves, for
                // `merkle_loop`: *leaf, *u, *u_end, L, root
                {&ld(&v_folded_len)} {&ld(&v_upos)} {&ld(&v_count)} add
                {&ld(&v_upos)} {&ld(&v_leafs)} addi 3 {&ld(&v_root)}
                {&region(Self::R_MERKLE_CALLS)} {&ld(&v_k)} push 16 mul add
                write_mem 5 write_mem 4 pop 1

                // record the call: count, *records, *values of the first
                // leaf, *q, ω^-1, alpha, alpha^k
                {&region(Self::R_CALLS)} {&ld(&v_k)} push 16 mul add
                {&ld(&v_q)} {&ld(&v_leafs)} addi 3 {&ld(&v_ybase)} {&ld(&v_count)}
                pick 4 write_mem 4
                {&ld(&v_omega)} invert pick 1 write_mem 1
                {&ld(&v_alpha)} pick 3 write_mem 3
                {&ld(&v_ak)} pick 3 write_mem 3 pop 1
                {&ld(&v_k)} addi 1 {&st(&v_k)}
                {&ld(&v_count)} {&st(&v_prev_count)}

                // the record of every distinct leaf
                {&set_xexp}
                {&ld(&v_leafs)} addi 1
                dup 0 {&ld(&v_count)} push {leaf_stride} mul add swap 1
                {&ld(&v_upos)} {&ld(&v_ybase)}
                call {unique_loop}
                pop 4
                return

            // Dequeue the next proof item, a `StirResponse`, and return its
            // queried leaves. Like `DequeueNextAs`, but without visiting every
            // leaf: with each leaf's size indicator 3k + 1 and length k, which
            // `unique_loop` asserts for every leaf, the size indicators are
            // canonical exactly if the ones checked here are. The item is not
            // part of the Fiat-Shamir transcript.
            // _ -> _ *queried_leafs
            {dequeue_response}:
                {&ld(&v_iter)}
                dup 0 addi 4 read_mem 1 addi 1 pick 1 addi 1 pick 1 write_mem 1 pop 1
                dup 0 read_mem 1 pop 1
                // _ *iter p
                dup 0 addi 1 read_mem 1 pop 1
                push {ProofItemVariant::StirResponse.bfield_codec_discriminant()} eq
                assert error_id {Self::WRONG_RESPONSE_ENCODING}

                // the authentication structure, of len digests
                dup 0 addi 4 read_mem 2 pop 1
                // _ *iter p len size
                push {Self::MAX_RESPONSE_LEN} dup 2 lt
                assert error_id {Self::WRONG_RESPONSE_ENCODING}
                pick 1 push {Digest::LEN} mul addi 1 dup 1 eq
                assert error_id {Self::WRONG_RESPONSE_ENCODING}
                dup 1 add addi 5
                // _ *iter p *queried_leafs

                dup 0 read_mem 2 pop 1
                // _ *iter p *queried_leafs count size
                push {Self::MAX_RESPONSE_LEN} dup 2 lt
                assert error_id {Self::WRONG_RESPONSE_ENCODING}
                pick 1 push {leaf_stride} mul addi 1 dup 1 eq
                assert error_id {Self::WRONG_RESPONSE_ENCODING}
                dup 1 add
                // _ *iter p *queried_leafs *next_item

                // the sizes of the item and of its payload end at *next_item
                dup 0 dup 3 push -1 mul add addi -1
                dup 3 read_mem 1 pop 1 eq
                assert error_id {Self::WRONG_RESPONSE_ENCODING}
                dup 0 dup 3 push -1 mul add addi -3
                dup 3 addi 2 read_mem 1 pop 1 eq
                assert error_id {Self::WRONG_RESPONSE_ENCODING}
                pick 3 write_mem 1 pop 1
                pick 1 pop 1
                return

            {init_output}:
                {&ld(&v_t)} {&ld(&v_out)} write_mem 1 {&st(&v_out_cursor)}
                return

            {sample_loop}: {&sample_loop_for(false)}
            {sample_loop_out}: {&sample_loop_for(true)}
            {accept}: {&accept_for(false)}
            {accept_out}: {&accept_for(true)}
        );
        let part_2 = unique_loop_code;
        let part_4 = triton_asm!(
            // Collect the out-of-domain points and answers that are distinct
            // from all in-domain points and from each other.
            {collect_ood}:
                push 0 {&st(&v_num_ood)}
                {&ld(&v_round_ptr)} addi 1 read_mem 1 pop 1 push 0
                call {collect_ood_loop}
                pop 2
                return

            // _ s k: the out-of-domain points lie outside the base field, which
            // contains the domain, and are distinct, so each is a new point of
            // the quotient set
            {collect_ood_loop}:
                dup 1 dup 1 eq skiz return
                {&ld(&v_ood_points)} dup 1 push 3 mul add addi 3 read_mem 3 pop 1
                {&st(&v_o)}
                call {append_ood}
                addi 1
                recurse

            // _ s k
            {append_ood}:
                {&ld(&v_o)}
                {&ld(&v_oodbase)} {&ld(&v_num_ood)} push 6 mul add
                write_mem 3
                {&ld(&v_ood_values)} dup 2 push 3 mul add addi 3 read_mem 3 pop 1
                pick 3 write_mem 3 pop 1
                {&ld(&v_num_ood)} addi 1 {&st(&v_num_ood)}
                return

            // The quotient set of this round has n = count + num_ood points.
            // Its interpolant A and the polynomial M of `ProofHints`, n
            // coefficients each, follow in the stream; `finish` checks them.
            {precompute}:
                {&ld(&v_count)} {&ld(&v_num_ood)} add {&st(&v_n)}

                // record the round: num_ood, *ood, n, *A, *M, ψ
                {&ld(&v_psi)}
                {&ld(&v_cursor)} {&ld(&v_n)} push 3 mul add
                {&ld(&v_cursor)} {&ld(&v_n)} {&ld(&v_oodbase)} {&ld(&v_num_ood)}
                {&region(Self::R_ROUNDS)} {&ld(&v_rho)} push 8 mul add
                write_mem 5 write_mem 3 pop 1
                {&ld(&v_cursor)} {&ld(&v_n)} push 6 mul add {&st(&v_cursor)}
                {&ld(&v_rho)} addi 1 {&st(&v_rho)}
                {&ld(&v_oodbase)} {&ld(&v_num_ood)} push 6 mul add {&st(&v_oodbase)}
                return

        );
        let part_5 = triton_asm!(
            {final_round}:
                call {sample_scalar_one} {&st(&v_alpha)}
                {&ld(&v_alpha)} {&xx_pow_k} {&st(&v_ak)}
                {&ld(&v_iter)} call {next_polynomial} addi 1 {&st(&v_poly)}

                {&read_param(param::FINAL_DEGREE)} addi 2
                {&ld(&v_poly)} read_mem 1 pop 1
                lt assert error_id {Self::FINAL_POLYNOMIAL_DEGREE_TOO_HIGH}

                {&read_param(param::FINAL_NUM_QUERIES)}
                call {process_queries}

                // Σ (P - P(p))/(X - p) follows in the stream
                {&ld(&v_cursor)} dup 0 {&st(&v_hf)}
                {&ld(&v_poly)} read_mem 1 pop 1 push 3 mul add {&st(&v_cursor)}
                return

            // After the last challenge: absorb the stream of the proof hints
            // into the sponge, squeeze gamma, and check all polynomials of the
            // hints at gamma, call by call.
            // Squeeze γ until γ^k lies outside the base field and γ is no
            // out-of-domain point. Then γ is not 0 and lies in no domain, and
            // no γ - p and no γ^k - x^k of the checks below is 0.
            {sample_gamma}:
                sponge_squeeze
                {&st(&v_gamma)} pop 5 pop 2
                {&ld(&v_gamma)} {&xx_pow_k}
                pop 1 push 0 eq swap 1 push 0 eq mul push 0 eq
                {&region(Self::R_OOD_NODES)} call {gamma_ood_loop} pop 1
                skiz return
                recurse

            // _ b *o → _ b' *o_end, for the out-of-domain points of all
            // rounds, 6 words apart
            {gamma_ood_loop}:
                dup 0 {&ld(&v_oodbase)} eq skiz return
                dup 0 addi 2 read_mem 3 pop 1
                {&ld(&v_gamma)} {&xfe_eq}
                push 0 eq pick 2 mul place 1
                addi 6
                recurse

            {finish}:
                {&ld(&v_cursor)} {&ld(&v_stream)} push -1 mul add
                addi 9 push 10 swap 1 div_mod pop 1 push 10 mul
                {&ld(&v_stream)} add
                push 0 push 0 push 0 push 0 {&ld(&v_stream)}
                call {absorb_loop}
                pop 5 pop 1
                call {sample_gamma}

                // gamma^k, and k gamma^(k - 1)
                {&ld(&v_gamma)} {&xx_pow_k} {&st(&v_gk)}
                {&ld(&v_gk)} {&ld(&v_gamma)} x_invert xx_mul
                push {FOLDING_FACTOR} xb_mul {&st(&v_ck)}

                {&ld(&v_k)} push 0
                call {call_loop}
                pop 2
                return

            // _ *end [4] *p
            {absorb_loop}:
                dup 5 dup 1 eq skiz return
                sponge_absorb_mem
                recurse

            // _ *c n -> _ [P(γ)], for the polynomial P with the n
            // coefficients at *c, by Horner's rule
            {horner}:
                dup 1 addi -1 place 2
                push 3 mul add addi -1
                {&ld(&v_gamma)} pick 3
                push 0 push 0 push 0
                call {horner_loop}
                place 7 place 7 place 7 pop 5
                return

            // _ *stop [γ] *p [acc]
            {horner_loop}:
                dup 7 dup 4 eq skiz return
                dup 6 dup 6 dup 6 xx_mul
                pick 3 read_mem 3 place 6
                xx_add
                recurse

            // Call κ of `process_queries`, of the full round κ or of the final
            // round K. For round ρ, with G its quotient set, A and M from the
            // stream, and w the points of the next call's leaves with
            // quotient values q_w,
            //
            //   N + Σ_w (A(γ) + q_w Z(γ) - g(w))/(γ - w) = M(γ),
            //   N = Σ_{p ∈ G} (A(γ) - a_p)/(γ - p), Z(γ) = ∏_{p ∈ G} (γ - p).
            //
            // As a rational function of γ, the left side has a pole at p
            // unless A(p) = a_p, and at w unless q_w = (g(w) - A(w))/Z(w).
            // The sum over w is A(γ) SW + Σ_w (g(w) - Z(γ) q_w)/(γ - w)·(-1),
            // with SW = Σ_w 1/(γ - w) = Σ_x kγ^(k-1)/(γ^k - x^k) over the
            // roots x of the leaves. The final round's P agrees with its
            // answers: Σ (P(γ) - a_p)/(γ - p) = H(γ).
            // _ calls κ
            {call_loop}:
                dup 1 dup 1 eq skiz return
                {&region(Self::R_CALLS)} dup 1 push 16 mul add {&st(&v_call)}
                dup 1 addi -1 dup 1 eq skiz call {final_a}
                dup 1 addi -1 dup 1 eq push 0 eq skiz call {round_a}
                dup 0 push 0 eq skiz call {plain_leaves}
                dup 0 push 0 eq push 0 eq skiz call {quotiented_leaves}
                call {nodes}
                dup 0 push 0 eq push 0 eq skiz call {check_prev}
                dup 1 addi -1 dup 1 eq skiz call {check_final}
                dup 1 addi -1 dup 1 eq push 0 eq skiz call {close_round}
                addi 1
                recurse

            {round_a}:
                {&region(Self::R_ROUNDS)} dup 1 push 8 mul add {&st(&v_rec)}
                {&field_of(&v_rec, 3)} {&field_of(&v_rec, 2)} call {horner} {&st(&v_ag)}
                return

            {final_a}:
                {&ld(&v_poly)} addi 1 {&ld(&v_poly)} read_mem 1 pop 1
                call {horner} {&st(&v_ag)}
                return

            // _ [alpha^k] [alpha] ωi *end *rec *f
            {plain_leaves}:
                {&ld(&v_call)} addi 10 read_mem 3 pop 1
                {&ld(&v_call)} addi 7 read_mem 3 pop 1
                {&field_of(&v_call, 4)}
                {&field_of(&v_call, 1)} {&field_of(&v_call, 0)} push {RECORD} mul add
                {&field_of(&v_call, 1)}
                {&field_of(&v_call, 2)}
                call {plain_leaf_loop}
                pop 5 pop 5
                return

            {plain_leaf_loop}:
                dup 2 dup 2 eq skiz return
                dup 0 dup 2 read_mem 1 pop 1
                // _ [ak] [alpha] ωi *end *rec *f *f x
                {&fold(6, 5)}
                // _ [ak] [alpha] ωi *end *rec *f [F]
                {&answer(4, 10)}
                addi {leaf_stride} pick 1 addi {RECORD} place 1
                recurse

            // _ calls κ -> _ calls κ, after the degree correction of the
            // previous round into ψ, ψ^(n+1), n + 1 and ω^-(n+1)
            // _ [alpha^k] [alpha] ωi *end *rec *f *q
            {quotiented_leaves}:
                {&region(Self::R_ROUNDS)} dup 1 addi -1 push 8 mul add
                dup 0 addi 7 read_mem 3 pop 1 {&st(&v_psi)}
                addi 2 read_mem 1 pop 1 addi 1 {&st(&v_e1)}
                {&ld(&v_e1)} push {omega.inverse()} pow {&st(&v_nu)}
                {&ld(&v_e1)} {&ld(&v_psi)} call {xfe_pow} {&st(&v_pp)}
                push 0 push 0 push 0 {&st(&v_w)}
                {&ld(&v_call)} addi 10 read_mem 3 pop 1
                {&ld(&v_call)} addi 7 read_mem 3 pop 1
                {&field_of(&v_call, 4)}
                {&field_of(&v_call, 1)} {&field_of(&v_call, 0)} push {RECORD} mul add
                {&field_of(&v_call, 1)}
                {&field_of(&v_call, 2)}
                {&field_of(&v_call, 3)}
                call {quotiented_leaf_loop}
                pop 5 pop 5 pop 1

                // SW, over the roots of the leaves
                {&ld(&v_gk)}
                {&field_of(&v_call, 1)} {&field_of(&v_call, 0)} push {RECORD} mul add
                {&field_of(&v_call, 1)}
                push 0 push 0 push 0
                call {sw_loop}
                {&st(&v_sw)} pop 5
                return

            {quotiented_leaf_loop}:
                dup 3 dup 3 eq skiz return
                dup 0 dup 3 read_mem 1 pop 1
                // _ [ak] [alpha] ωi *end *rec *f *q *q x
                {&fold_dc(7)}
                // _ [ak] [alpha] ωi *end *rec *f *q [F]
                {&answer(5, 11)}
                // _ [ak] [alpha] ωi *end *rec *f *q
                {&ld(&v_gamma)} {&ld(&v_pnz)}
                dup 10
                dup 7 addi {leaf_words - 1}
                dup 9 addi {leaf_words - 1}
                dup 11 read_mem 1 pop 1 dup 3 mul push -1 mul
                push 0 push 0 push 0
                {&w_steps}
                place 12 place 12 place 12 pop 5 pop 5
                {&ld(&v_w)} xx_add {&st(&v_w)}
                addi {leaf_words} pick 1 addi {leaf_stride} place 1
                pick 2 addi {RECORD} place 2
                recurse

            // _ [γ^k] *end *rec [SW]
            {sw_loop}:
                dup 4 dup 4 eq skiz return
                dup 3 addi 1 read_mem 1 pop 1
                dup 8 dup 8 dup 8
                pick 3 push -1 mul add x_invert xx_add
                pick 3 addi {RECORD} place 3
                recurse

            // N and Z over the records of the call
            {nodes}:
                {&ld(&v_gamma)}
                {&field_of(&v_call, 1)} {&field_of(&v_call, 0)} push {RECORD} mul add addi 4
                {&field_of(&v_call, 1)} addi 4
                push 0 push 0 push 1
                push 0 push 0 push 0
                call {node_loop}
                {&st(&v_nacc)} {&st(&v_zacc)} pop 5
                return

            // _ [γ] *end *p [Z] [N], with *p the last word of a record
            {node_loop}:
                dup 7 dup 7 eq skiz return
                pick 6 read_mem 4 addi {RECORD + 4} place 10
                // _ [γ] *end *p' [Z] [N] [b] y
                dup 14 dup 14 dup 14 pick 3 push -1 mul add
                dup 2 dup 2 dup 2 pick 14 pick 14 pick 14 xx_mul
                place 11 place 11 place 11
                x_invert xx_mul xx_add
                recurse

            {check_prev}:
                {&ld(&v_sw)} {&ld(&v_ck)} xx_mul {&ld(&v_pa)} xx_mul
                {&ld(&v_pn)} xx_add
                {&ld(&v_w)} {&neg} xx_add
                {&ld(&v_pm)} {&xfe_eq}
                assert error_id {Self::WRONG_QUOTIENT_HINTS}
                return

            {check_final}:
                {&ld(&v_hf)} {&ld(&v_poly)} read_mem 1 pop 1 call {horner}
                {&ld(&v_nacc)} {&xfe_eq}
                assert error_id {Self::FINAL_EVALUATION_MISMATCH}
                return

            // Add the out-of-domain points of round κ to N and Z, and keep
            // the round for the next call.
            {close_round}:
                {&field_of(&v_rec, 0)} push 0 call {ood_loop} pop 2
                {&ld(&v_nacc)} {&st(&v_pn)}
                {&ld(&v_zacc)} {&neg} {&st(&v_pnz)}
                {&ld(&v_ag)} {&st(&v_pa)}
                {&field_of(&v_rec, 4)} {&field_of(&v_rec, 2)} call {horner} {&st(&v_pm)}
                return

            // _ num i
            {ood_loop}:
                dup 1 dup 1 eq skiz return
                {&field_of(&v_rec, 1)} dup 1 push 6 mul add
                dup 0 addi 2 read_mem 3 pop 1
                {&neg} {&ld(&v_gamma)} xx_add
                dup 2 dup 2 dup 2 {&ld(&v_zacc)} xx_mul {&st(&v_zacc)}
                x_invert
                pick 3 addi 5 read_mem 3 pop 1
                {&neg} {&ld(&v_ag)} xx_add
                xx_mul {&ld(&v_nacc)} xx_add {&st(&v_nacc)}
                addi 1
                recurse

        );
        let path_label = |v: usize| format!("{merkle_leaf_loop}_v{v}");
        let mut path_dispatch = vec![];
        let mut path_loops = vec![];
        for v in 0..8 {
            path_dispatch.extend(triton_asm!(
                {&ld(&v_path)} push {v} eq skiz call {path_label(v)}
            ));
            let path = [
                vec![triton_asm!(merkle_step); v % 4].concat(),
                if v >= 4 {
                    triton_asm!(call { merkle_traverse })
                } else {
                    vec![]
                },
            ]
            .concat();
            path_loops.extend(triton_asm!(
                // _ L *u_end *u *leaf [root]
                {path_label(v)}:
                    dup 6 dup 8 eq skiz return
                    push 1 dup 9 dup 8 read_mem 1 pop 1 add
                    // _ L *u_end *u *leaf [root] 1 (node index L + f)
                    // `hash_varlen` of the 3k words of the leaf, inlined.
                    // `sponge_absorb_mem` overwrites the 4 words below the pointer.
                    push 0 push 0 push 0 push 0 dup 11
                    sponge_init
                    {&leaf_hash}
                    pop 4
                    sponge_squeeze pick 9 pick 9 pick 9 pick 9 pick 9 pop 5
                    {&path}
                    // _ L *u_end *u *leaf [root] 1 1 [computed root]
                    pick 5 pop 1 pick 5 pop 1
                    assert_vector error_id {Self::WRONG_MERKLE_ROOT}
                    pick 5 addi {leaf_stride} place 5
                    pick 6 addi 1 place 6
                    recurse
            ));
        }
        let part_6 = triton_asm!(
            // _ n c, over the calls of `process_queries`
            {merkle_loop}:
                dup 1 dup 1 eq skiz return
                {&region(Self::R_MERKLE_CALLS)} dup 1 push 16 mul add addi 8
                read_mem 5 read_mem 4 pop 1
                call {merkle_leaf_loop}
                pop 5 pop 4
                addi 1
                recurse

            // _ L *u_end *u *leaf [root], with *leaf the leaf's first value:
            // the variant of the path for the tree of height h = log₂ L,
            // r = h mod 4 single steps, then steps of four if h ≥ 4
            {merkle_leaf_loop}:
                dup 8 log_2_floor push 4 swap 1 div_mod
                swap 1 push 0 eq push 0 eq push 4 mul add {&st(&v_path)}
                {&path_dispatch}
                return

            {merkle_traverse}:
                merkle_step merkle_step merkle_step merkle_step
                recurse_or_return
            {&path_loops}
        );

        // Deferring: instead of the checks of `finish`, write their inputs to
        // the record, as `deferred::Shape::regions` lists them.
        let rec = |offset: usize| triton_asm!({&ld(&v_record)} addi {offset});
        let scalar_address = |i: usize| rec(record::SCALARS + 3 * i);
        let part_7 = triton_asm!(
            {finish_deferred}:
                // the hints and γ, as in `finish`
                {&ld(&v_cursor)} {&ld(&v_stream)} push -1 mul add
                addi 9 push 10 swap 1 div_mod pop 1 push 10 mul
                {&ld(&v_stream)} add
                push 0 push 0 push 0 push 0 {&ld(&v_stream)}
                call {absorb_loop}
                pop 5 pop 1
                call {sample_gamma}

                // the binding words: all items of the transcript, the hints
                // and γ come before them
                sponge_squeeze
                {&rec(record::BINDING)} write_mem 5 write_mem 5 pop 1

                push 0 push 1 push 0 {&scalar_address(scalar::E)} write_mem 3 pop 1
                {&ld(&v_gamma)} {&scalar_address(scalar::GAMMA)} write_mem 3 pop 1

                {&ld(&v_k)} push 0 call {defer_calls} pop 2
                {&ld(&v_rho)} push 0 call {defer_rounds} pop 2

                // the final polynomial and H
                {&ld(&v_poly)} addi 1 {&ld(&v_poly)} read_mem 1 pop 1
                {&read_param(param::FINAL_DEGREE)} addi 1
                push 1 {&ld(&v_record)} call {append_region}
                {&ld(&v_hf)} {&ld(&v_poly)} read_mem 1 pop 1
                {&read_param(param::FINAL_DEGREE)} addi 1
                push 1 {&ld(&v_record)} call {append_region}
                return

            // _ calls c: the leaves, their records and their quotient values,
            // and α
            {defer_calls}:
                dup 1 dup 1 eq skiz return
                {&region(Self::R_CALLS)} dup 1 push 16 mul add {&st(&v_call)}
                {&read_param(param::FINAL_NUM_QUERIES)} {&st(&v_t)}
                {&ld(&v_rho)} dup 1 lt skiz call {defer_round_t}
                {&field_of(&v_call, 2)} addi -2
                {&field_of(&v_call, 0)} push {leaf_stride} mul
                {&ld(&v_t)} push {leaf_stride} mul
                push 0 {&ld(&v_record)} call {append_region}
                {&field_of(&v_call, 1)}
                {&field_of(&v_call, 0)} push {RECORD} mul
                {&ld(&v_t)} push {RECORD} mul
                push 0 {&ld(&v_record)} call {append_region}
                dup 0 push 0 eq push 0 eq skiz call {defer_q}
                {&ld(&v_call)} addi 7 read_mem 3 pop 1
                dup 3 push 3 mul {&scalar_address(scalar::FIXED)} add write_mem 3 pop 1
                addi 1
                recurse

            // _ calls c, for a full round c: its t
            {defer_round_t}:
                dup 0 push 2 mul {&ld(&v_params)} add addi {param::ROUNDS}
                read_mem 1 pop 1 {&st(&v_t)}
                return

            {defer_q}:
                {&field_of(&v_call, 3)}
                {&field_of(&v_call, 0)} push {FOLDING_FACTOR} mul
                {&ld(&v_t)} push {FOLDING_FACTOR} mul
                push 1 {&ld(&v_record)} call {append_region}
                return

            // _ rounds ρ: A, M, the out-of-domain points and answers, and ψ,
            // ψ^(n+1) and ω^-(n+1)
            {defer_rounds}:
                dup 1 dup 1 eq skiz return
                {&region(Self::R_ROUNDS)} dup 1 push 8 mul add {&st(&v_rec)}
                dup 0 push 2 mul {&ld(&v_params)} add addi {param::ROUNDS + 1}
                read_mem 2 pop 1 add {&st(&v_t)}
                {&field_of(&v_rec, 3)} {&field_of(&v_rec, 2)} {&ld(&v_t)}
                push 1 {&ld(&v_record)} call {append_region}
                {&field_of(&v_rec, 4)} {&field_of(&v_rec, 2)} {&ld(&v_t)}
                push 1 {&ld(&v_record)} call {append_region}
                {&field_of(&v_rec, 1)} {&field_of(&v_rec, 0)} push 2 mul dup 0
                push 1 {&ld(&v_record)} call {append_region}
                dup 0 push 3 mul {&ld(&v_k)} add push 3 mul
                {&scalar_address(scalar::FIXED)} add
                {&ld(&v_rec)} addi 7 read_mem 3 pop 1
                pick 3 write_mem 3
                {&field_of(&v_rec, 2)} addi 1
                {&ld(&v_rec)} addi 7 read_mem 3 pop 1 call {xfe_pow}
                pick 3 write_mem 3
                push 0 push 0 {&field_of(&v_rec, 2)} addi 1 push {omega.inverse()} pow
                pick 3 write_mem 3 pop 1
                addi 1
                recurse
        );

        let part_7 = if self.defer { part_7 } else { vec![] };
        [part_0, part_1, part_2, part_4, part_5, part_6, part_7].concat()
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

    /// For the error ids, which do not depend on the folding factor.
    type Verify = StirVerify<16>;

    /// The smallest log₂ of the padded height with at least one full round.
    fn with_full_round() -> u32 {
        (MIN_LOG2_PADDED_HEIGHT..=MAX_LOG2_PADDED_HEIGHT)
            .find(|&h| !stir_for(&stark(), h).round_queries().is_empty())
            .unwrap()
    }

    /// The STARK of the tests: STIR, with the log₂ of its folding factor from
    /// the environment variable `LOG2_K` if it is set, in the proven regime if
    /// the environment variable `PROVEN` is set.
    fn stark() -> Stark {
        let mut stark = Stark::default();
        if let Ok(log2_k) = std::env::var("LOG2_K") {
            stark = stark.with_log2_stir_folding_factor(log2_k.parse().unwrap());
        }
        if std::env::var("PROVEN").is_ok() {
            return stark.with_soundness(triton_vm::low_degree_test::ProximityRegime::Proven);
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
        hints: ProofHints,
    ) -> (Program, NonDeterminism) {
        let mut library = Library::new();
        let derive = library.import(Box::new(DeriveStirFromStark { stark: stark() }));
        let verify = library.import(stir_verify_for(&stark()));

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
        let nondeterminism = NonDeterminism::default()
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
        let (digests, hints, _) = extract_nondeterminism(&stir, &mut proof_stream.clone());
        let (program, nondeterminism) =
            program_and_nondeterminism(log2_padded_height, &proof_stream, digests, hints);
        println!(
            "rounds (t, s): {:?}, final t: {}",
            stir.round_queries(),
            stir.final_num_in_domain_queries()
        );
        // exclusive cycles and RAM rows per subroutine
        let mut vm_state = VMState::new(program.clone(), PublicInput::default(), nondeterminism);
        let mut counts = HashMap::<String, (u64, u64)>::new();
        let mut op_stack_rows = 0_u64;
        let mut ops = HashMap::<String, u64>::new();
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
            let arithmetic = [
                "call_loop",
                "round_a",
                "final_a",
                "horner",
                "horner_loop",
                "plain_leaves",
                "plain_leaf_loop",
                "quotiented_leaves",
                "quotiented_leaf_loop",
                "sw_loop",
                "nodes",
                "node_loop",
                "check_prev",
                "check_final",
                "close_round",
                "ood_loop",
                "xfe_mod_pow_u32",
                "xfe_mod_pow_u32_loop",
            ];
            if arithmetic.iter().any(|a| callee.ends_with(a)) {
                let name = vm_state.current_instruction().unwrap().name().to_string();
                *ops.entry(name).or_default() += 1;
            }
            let entry = counts.entry(callee).or_default();
            entry.0 += 1;
            entry.1 += ram_rows;
            op_stack_rows += vm_state
                .step()
                .unwrap()
                .iter()
                .filter(|call| matches!(call, triton_vm::vm::CoProcessorCall::OpStack(_)))
                .count() as u64;
        }
        let (cycles, ram): (u64, u64) = (
            counts.values().map(|c| c.0).sum(),
            counts.values().map(|c| c.1).sum(),
        );
        println!("total: {cycles} cycles, {ram} RAM rows, {op_stack_rows} OpStack rows");
        for (name, c) in ops.iter().sorted_by_key(|(_, c)| std::cmp::Reverse(**c)) {
            println!("op {c:>8} {name}");
        }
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
        hints: ProofHints,
    ) -> Result<VMState, InstructionError> {
        run_tasm_with_hints_at(log2_padded_height, proof_stream, digests, hints, None)
    }

    /// [`run_tasm`], with the proof hints at the given address.
    fn run_tasm_with_hints_at(
        log2_padded_height: u32,
        proof_stream: &ProofStream,
        digests: Vec<Digest>,
        hints: ProofHints,
        hints_pointer: Option<BFieldElement>,
    ) -> Result<VMState, InstructionError> {
        let modify_memory = |_: &mut HashMap<_, _>| ();
        run_tasm_with_memory(
            log2_padded_height,
            proof_stream,
            digests,
            hints,
            hints_pointer,
            &modify_memory,
        )
    }

    /// [`run_tasm_with_hints_at`], with memory modified before the run.
    fn run_tasm_with_memory(
        log2_padded_height: u32,
        proof_stream: &ProofStream,
        digests: Vec<Digest>,
        hints: ProofHints,
        hints_pointer: Option<BFieldElement>,
        modify_memory: &dyn Fn(&mut HashMap<BFieldElement, BFieldElement>),
    ) -> Result<VMState, InstructionError> {
        let mut library = Library::new();
        let derive = library.import(Box::new(DeriveStirFromStark { stark: stark() }));
        let verify = library.import(stir_verify_for(&stark()));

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
        modify_memory(&mut memory);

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
        let nondeterminism = NonDeterminism::default()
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
        let (digests, hints, postscript) = extract_nondeterminism(&stir, &mut rust_stream);
        let expected = postscript
            .first_round_indices()
            .iter()
            .map(|&i| i as u32)
            .zip_eq(postscript.partial_first_codeword.iter().copied())
            .collect_vec();

        let vm_state = run_tasm(log2_padded_height, &proof_stream, digests, hints).unwrap();
        assert_eq!(empty_stack().len() + 1, vm_state.op_stack.stack.len());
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

    /// Change the hints in various ways, and check that the snippet rejects.
    #[test]
    fn wrong_hints_are_rejected() {
        let log2_padded_height = with_full_round();
        let stir = stir_for(&stark(), log2_padded_height);
        let proof_stream = honest_proof_stream(&stir, 0);
        let (digests, hints, postscript) = extract_nondeterminism(&stir, &mut proof_stream.clone());
        let assert_rejects = |hints: ProofHints, address, error_id, what: &str| {
            let err = run_tasm_with_hints_at(
                log2_padded_height,
                &proof_stream,
                digests.clone(),
                hints,
                address,
            )
            .unwrap_err();
            let InstructionError::AssertionFailed(assertion) = err else {
                panic!("{what}: unexpected error: {err}");
            };
            assert_eq!(Some(error_id), assertion.id, "{what}");
        };
        let with_stream = |modify: &dyn Fn(&mut Vec<BFieldElement>)| {
            let mut hints = hints.clone();
            modify(&mut hints.stream);
            hints
        };

        // a repeated index, two swapped indices, an index outside the domain
        let repeat = |t: &mut Vec<BFieldElement>| t[0] = t[1];
        let swap = |t: &mut Vec<BFieldElement>| t.swap(0, 1);
        let outside = |t: &mut Vec<BFieldElement>| t[1] = bfe!(1_u64 << 31);
        let modifications: [&TokenModification<'_>; 3] = [&repeat, &swap, &outside];
        for modify in modifications {
            let error_id = Verify::WRONG_DISTINCT_INDICES;
            assert_rejects(with_stream(modify), None, error_id, "indices");
        }

        // a map without its entries, or with a wrong position
        let without_entries = ProofHints {
            map: HashMap::new(),
            ..hints.clone()
        };
        let mut wrong_position = hints.clone();
        let (&offset, _) = hints.map.iter().find(|&(_, &k)| k == bfe!(1)).unwrap();
        wrong_position.map.insert(offset, bfe!(0));
        for wrong_map in [without_entries, wrong_position] {
            let error_id = Verify::WRONG_DISTINCT_INDICES;
            assert_rejects(wrong_map, None, error_id, "map");
        }

        // hints that leave page 0, or wrap around the field
        for address in [bfe!((1_u64 << 32) - hints.len() + 1), bfe!(-1)] {
            let error_id = Verify::PROOF_HINTS_OUTSIDE_PAGE_0;
            assert_rejects(hints.clone(), Some(address), error_id, "address");
        }

        // A and M of the first round, the quotient values of the second call,
        // and the polynomial of the final round
        let num_distinct = |k: usize| calls(&postscript).nth(k).unwrap().1.len();
        let n = postscript.rounds[0].quotient_set.len();
        let a = num_distinct(0);
        let q = a + 6 * n + num_distinct(1);
        let last = hints.stream.len() - 1;
        for (word, error_id) in [
            (a, Verify::WRONG_QUOTIENT_HINTS),
            (a + 3 * n - 1, Verify::WRONG_QUOTIENT_HINTS),
            (a + 3 * n, Verify::WRONG_QUOTIENT_HINTS),
            (a + 6 * n - 1, Verify::WRONG_QUOTIENT_HINTS),
            (q, Verify::WRONG_QUOTIENT_HINTS),
            (
                q + 3 * stir.folding_factor() * num_distinct(1) - 1,
                Verify::WRONG_QUOTIENT_HINTS,
            ),
            (last, Verify::FINAL_EVALUATION_MISMATCH),
        ] {
            let hints = with_stream(&|t| t[word] += bfe!(1));
            assert_rejects(hints, None, error_id, &format!("word {word}"));
        }
    }

    /// Change one size indicator of the first `StirResponse` in memory, and
    /// check that the snippet rejects.
    #[test]
    fn non_canonical_responses_are_rejected() {
        let log2_padded_height = with_full_round();
        let stir = stir_for(&stark(), log2_padded_height);
        let proof_stream = honest_proof_stream(&stir, 0);
        let (digests, hints, _) = extract_nondeterminism(&stir, &mut proof_stream.clone());

        // the address of the item's size indicator
        let mut memory = HashMap::new();
        encode_to_memory(&mut memory, bfe!(0), &proof_stream);
        let response = proof_stream
            .items
            .iter()
            .find(|item| matches!(item, ProofItem::StirResponse(_)))
            .unwrap();
        let encoding = vec![response.clone()].encode()[1..].to_vec();
        let item = (0..memory.len() as u64)
            .find(|&a| {
                (0..encoding.len() as u64).all(|i| memory[&bfe!(a + i)] == encoding[i as usize])
            })
            .unwrap();
        let auth_size = encoding[3].value();
        let leaves = item + 5 + auth_size;

        for (offset, error_id) in [
            (item, Verify::WRONG_RESPONSE_ENCODING),
            (item + 1, Verify::WRONG_RESPONSE_ENCODING),
            (item + 2, Verify::WRONG_RESPONSE_ENCODING),
            (item + 3, Verify::WRONG_RESPONSE_ENCODING),
            (item + 4, Verify::WRONG_RESPONSE_ENCODING),
            (leaves - 1, Verify::WRONG_RESPONSE_ENCODING),
            (leaves, Verify::WRONG_RESPONSE_ENCODING),
            (leaves + 1, Verify::WRONG_LEAF_SIZE_INDICATOR),
            (
                leaves + 2 + (3 * stir.folding_factor() as u64 + 2) * 5,
                Verify::WRONG_LEAF_LENGTH,
            ),
        ] {
            let modify_memory = |memory: &mut HashMap<BFieldElement, BFieldElement>| {
                *memory.get_mut(&bfe!(offset)).unwrap() += bfe!(1);
            };
            let err = run_tasm_with_memory(
                log2_padded_height,
                &proof_stream,
                digests.clone(),
                hints.clone(),
                None,
                &modify_memory,
            )
            .unwrap_err();
            let InstructionError::AssertionFailed(assertion) = err else {
                panic!("offset {offset}: unexpected error: {err}");
            };
            assert_eq!(Some(error_id), assertion.id, "offset {offset}");
        }
    }

    /// Modify one proof item, and check that Rust and tasm both reject the
    /// proof. The digests are those of the honest proof.
    #[test]
    fn modified_proofs_are_rejected_by_both_verifiers() {
        let log2_padded_height = with_full_round();
        let stir = stir_for(&stark(), log2_padded_height);
        let honest = honest_proof_stream(&stir, 0);
        let (digests, hints, _) = extract_nondeterminism(&stir, &mut honest.clone());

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
                    coefficients.resize(
                        stir_for(&stark(), with_full_round()).final_degree() + 2,
                        xfe!(1),
                    );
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
                hints.clone(),
            );
            assert!(tasm.is_err(), "modification {i}: tasm accepts");
        }
    }
}
