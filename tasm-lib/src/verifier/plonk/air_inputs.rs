//! The input of the AIR relation of one proof, and the record in which a
//! [`StarkVerify`](crate::verifier::stark_verify::StarkVerify) that defers the
//! AIR leaves it.
//!
//! The *AIR relation* of a proof holds if
//! `Σ_i α^i · C_i(rows, challenges) · Z⁻¹_type(i) = Q`, where `C_i` is the
//! `i`-th constraint after degree lowering in the order of the Rust
//! verifier, `α` the quotient weight, `Z⁻¹_type(i)` the inverse of the
//! zerofier of the constraint's type at the out-of-domain point, and `Q` the
//! out-of-domain value of the quotient that the verifier computes from the
//! quotient segments. This is the check that `Verifier::verify` of triton-vm
//! performs after reading the out-of-domain rows.
//!
//! The *input* of the relation is the list of extension-field elements, in
//! this order: the current main row, the current auxiliary row, the next main
//! row, the next auxiliary row, the challenges, `α`, the four inverse
//! zerofiers (initial, consistency, transition, terminal), and `Q`.

use anyhow::Context;
use anyhow::Result;
use triton_vm::arithmetic_domain::ArithmeticDomain;
use triton_vm::challenges::Challenges;
use triton_vm::prelude::*;
use triton_vm::proof_stream::ProofStream;
use triton_vm::table::NUM_QUOTIENT_SEGMENTS;
use triton_vm::table::master_table::MasterAuxTable;
use triton_vm::table::master_table::MasterMainTable;
use twenty_first::math::traits::ModPowU64;

/// The number of main and auxiliary columns.
pub const NUM_MAIN: usize = MasterMainTable::NUM_COLUMNS;
pub const NUM_AUX: usize = MasterAuxTable::NUM_COLUMNS;

/// The number of elements of the input after the four rows: the challenges,
/// `α`, the four inverse zerofiers and `Q`.
pub const NUM_TAIL: usize = Challenges::COUNT + 6;

/// The number of elements of the input.
pub const NUM_INPUTS: usize = 2 * NUM_MAIN + 2 * NUM_AUX + NUM_TAIL;

/// The number of inputs of one copy of the PLONK circuit: the input of the
/// AIR relation, then the blinder.
pub const NUM_CIRCUIT_INPUTS: usize = NUM_INPUTS + 1;

/// The words of the record that a `StarkVerify` deferring the AIR writes for
/// one proof, by offset from the record's address.
pub mod record {
    use super::*;

    /// Four pointers to the first element of an out-of-domain row: the next
    /// auxiliary, the next main, the current auxiliary and the current main
    /// row, in this order.
    pub const ROW_POINTERS: usize = 0;

    /// The 10 binding words: the words that the sponge of `StirVerify`
    /// squeezes after it has absorbed every item of the transcript and the
    /// proof hints and has sampled its point γ. The sponge of the PLONK proof
    /// absorbs them for this proof.
    pub const BINDING: usize = 4;

    /// The tail of the input, [`NUM_TAIL`] extension-field elements: the
    /// challenges, `α`, the inverse zerofiers and `Q`.
    pub const TAIL: usize = BINDING + 10;
    pub const CHALLENGES: usize = TAIL;
    pub const ALPHA: usize = CHALLENGES + 3 * Challenges::COUNT;
    pub const ZEROFIER_INVERSES: usize = ALPHA + 3;
    pub const QUOTIENT_VALUE: usize = ZEROFIER_INVERSES + 12;

    /// The blinder, an extension-field element that the verifier does not
    /// write: the PLONK prover supplies it in memory.
    pub const BLINDER: usize = QUOTIENT_VALUE + 3;

    /// The key of the deferred checks, see [`key_code`](super::key_code).
    pub const KEY: usize = BLINDER + 3;

    /// The number of regions of the deferred checks, then their
    /// descriptors, [`DESCRIPTOR`] words each: the kind (0 for words, 1 for
    /// extension-field elements), the number of cells, the number of cells
    /// the verifier filled, and the address of the first word.
    pub const NUM_REGIONS: usize = KEY + 1;
    pub const REGIONS: usize = NUM_REGIONS + 1;
    pub const DESCRIPTOR: usize = 4;
    pub const MAX_REGIONS: usize = 64;

    /// The scalars of the deferred checks, extension-field elements.
    pub const SCALARS: usize = REGIONS + DESCRIPTOR * MAX_REGIONS;
    pub const MAX_SCALARS: usize = 64;

    /// The number of words of a record.
    pub const SIZE: usize = SCALARS + 3 * MAX_SCALARS;
}

/// The word that identifies a [`Key`](super::deferred::Key): `16·h + 4·g + e`
/// for the log₂ `h` of the padded height and a term with `g < 4` groups and
/// `e`, and `16·h` without a term.
pub fn key_code(key: &super::deferred::Key) -> u64 {
    let term = key.term.map_or(0, |t| {
        assert!(t.groups < 4 && (1..=3).contains(&t.e));
        4 * t.groups as u64 + u64::from(t.e)
    });
    16 * u64::from(key.log2_padded_height) + term
}

/// The input of the AIR relation of one proof, and the three weights that the
/// Rust verifier samples after the out-of-domain quotient segments.
///
/// The weights are not the binding words that a `StarkVerify` deferring the
/// AIR writes to [`record::BINDING`]: those come from the sponge of
/// `StirVerify`, after its point γ. Only tests use them as binding words.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AirInputs {
    pub curr_main: Vec<XFieldElement>,
    pub curr_aux: Vec<XFieldElement>,
    pub next_main: Vec<XFieldElement>,
    pub next_aux: Vec<XFieldElement>,
    pub challenges: Vec<XFieldElement>,
    pub alpha: XFieldElement,
    pub zerofier_inverses: [XFieldElement; 4],
    pub quotient_value: XFieldElement,
    pub binding: [XFieldElement; 3],
}

impl AirInputs {
    /// Replay the transcript of the Rust verifier on `claim` and `proof` up to
    /// the first weights after the check of the quotient, and collect the
    /// input. Does not check the AIR relation.
    pub fn of(stark: &Stark, claim: &Claim, proof: &Proof) -> Result<Self> {
        let mut proof_stream = ProofStream::try_from(proof)?;
        proof_stream.alter_fiat_shamir_state_with(claim);
        let log2_padded_height = proof_stream.dequeue()?.try_into_log2_padded_height()?;
        let padded_height = 1_usize
            .checked_shl(log2_padded_height)
            .context("padded height")?;
        let trace_domain_len = stark.trace_domain_len(padded_height)?;

        proof_stream.dequeue()?.try_into_merkle_root()?;
        let weights = proof_stream.sample_scalars(Challenges::SAMPLE_COUNT);
        let challenges = Challenges::new(weights, claim);
        proof_stream.dequeue()?.try_into_merkle_root()?;
        let alpha = proof_stream.sample_scalars(1)[0];
        proof_stream.dequeue()?.try_into_merkle_root()?;

        let generator = ArithmeticDomain::generator_for_length(trace_domain_len as u64)?;
        let z = Stark::sample_out_of_domain_point(&mut proof_stream);
        let curr_main = proof_stream.dequeue()?.try_into_out_of_domain_main_row()?;
        let curr_aux = proof_stream.dequeue()?.try_into_out_of_domain_aux_row()?;
        let next_main = proof_stream.dequeue()?.try_into_out_of_domain_main_row()?;
        let next_aux = proof_stream.dequeue()?.try_into_out_of_domain_aux_row()?;
        let segments_p = proof_stream
            .dequeue()?
            .try_into_out_of_domain_quot_segments()?;
        let segments_r = proof_stream
            .dequeue()?
            .try_into_out_of_domain_quot_segments()?;
        let horner = |segments: &[XFieldElement], x: XFieldElement| {
            segments.iter().rev().fold(xfe!(0), |acc, &s| acc * x + s)
        };
        let quotient_value = horner(&segments_p[..], z) + horner(&segments_r[..], z * Stark::ZETA);
        let binding = proof_stream.sample_scalars(3).try_into().unwrap();

        let consistency = (z.mod_pow_u64(trace_domain_len as u64) - bfe!(1)).inverse();
        let except_last_row = z - generator.inverse();
        let zerofier_inverses = [
            (z - bfe!(1)).inverse(),
            consistency,
            except_last_row * consistency,
            except_last_row.inverse(),
        ];
        debug_assert_eq!(NUM_QUOTIENT_SEGMENTS, segments_p.len());

        Ok(Self {
            curr_main: curr_main.to_vec(),
            curr_aux: curr_aux.to_vec(),
            next_main: next_main.to_vec(),
            next_aux: next_aux.to_vec(),
            challenges: challenges.challenges.to_vec(),
            alpha,
            zerofier_inverses,
            quotient_value,
            binding,
        })
    }

    /// The tail of the input: the challenges, `α`, the inverse zerofiers and
    /// `Q`.
    pub fn tail(&self) -> Vec<XFieldElement> {
        [
            self.challenges.clone(),
            vec![self.alpha],
            self.zerofier_inverses.to_vec(),
            vec![self.quotient_value],
        ]
        .concat()
    }

    /// The input, in the order of the [module documentation](self).
    pub fn inputs(&self) -> Vec<XFieldElement> {
        [
            self.curr_main.clone(),
            self.curr_aux.clone(),
            self.next_main.clone(),
            self.next_aux.clone(),
            self.tail(),
        ]
        .concat()
    }

    /// The three weights of `binding`, 9 words, followed by a zero word.
    /// These are not the words of [`record::BINDING`], which a record of
    /// `StarkVerify` holds.
    pub fn binding_words(&self) -> [BFieldElement; 10] {
        let mut words = [bfe!(0); 10];
        for (i, x) in self.binding.iter().enumerate() {
            words[3 * i..3 * i + 3].copy_from_slice(&x.coefficients);
        }
        words
    }
}

/// Append a region to the record.
///
/// ```text
/// BEFORE: _ *first_word num_filled num_cells kind *record
/// AFTER:  _
/// ```
#[derive(Debug, Clone, Copy)]
pub struct AppendRegion;

impl crate::prelude::BasicSnippet for AppendRegion {
    fn parameters(&self) -> Vec<(crate::prelude::DataType, String)> {
        use crate::prelude::DataType;
        ["*first_word", "num_filled", "num_cells", "kind", "*record"]
            .map(|n| (DataType::Bfe, n.to_owned()))
            .to_vec()
    }

    fn return_values(&self) -> Vec<(crate::prelude::DataType, String)> {
        vec![]
    }

    fn entrypoint(&self) -> String {
        "tasmlib_verifier_plonk_append_region".to_owned()
    }

    fn code(&self, _: &mut crate::library::Library) -> Vec<LabelledInstruction> {
        use record::*;
        triton_asm!(
            {self.entrypoint()}:
                // _ *w f c k *record
                dup 0 addi {NUM_REGIONS} read_mem 1 pop 1
                // _ *w f c k *record n
                dup 0 addi 1 dup 2 addi {NUM_REGIONS} write_mem 1 pop 1
                push {DESCRIPTOR} mul add addi {REGIONS}
                // _ *w f c k *descriptor
                write_mem 4 pop 1
                return
        )
    }
}
