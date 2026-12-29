use triton_vm::challenges::Challenges;
use triton_vm::low_degree_test::LowDegreeTest;
use triton_vm::prelude::*;
use triton_vm::proof_item::ProofItemVariant;
use triton_vm::proof_stream::ProofStream;
#[cfg(test)]
use triton_vm::stark::LdtChoice;
use triton_vm::table::NUM_QUOTIENT_SEGMENTS;
use triton_vm::table::NUM_RANDOMIZED_QUOTIENT_SEGMENTS;
use triton_vm::table::master_table::MasterAuxTable;
use triton_vm::table::master_table::MasterMainTable;
use twenty_first::math::x_field_element::EXTENSION_DEGREE;
use twenty_first::prelude::MerkleTreeInclusionProof;

use super::master_table::air_constraint_evaluation::AirConstraintEvaluation;
use super::master_table::air_constraint_evaluation::MemoryLayout;
use crate::arithmetic::bfe::primitive_root_of_unity::PrimitiveRootOfUnity;
use crate::array::horner_evaluation::HornerEvaluation;
use crate::array::horner_rows::{
    HornerOfTwoRows, HornerOfXfes, write_alpha_powers, write_leaf_weights, write_powers,
    write_powers_times_top,
};
use crate::array::inner_product_of_xfes::InnerProductOfXfes;
use crate::hashing::algebraic_hasher::sample_scalars_static_length_dyn_malloc::SampleScalarsStaticLengthDynMalloc;
use crate::library::StaticAllocation;
use crate::memory::dyn_malloc::DynMalloc;
use crate::prelude::*;
use crate::verifier::challenges;
use crate::verifier::claim::instantiate_fiat_shamir_with_claim::InstantiateFiatShamirWithClaim;
use crate::verifier::claim::shared::claim_type;
use crate::verifier::master_table::divide_out_zerofiers::DivideOutZerofiers;
use crate::verifier::master_table::verify_divined_table_rows::VerifyDivinedTableRows;
use crate::verifier::master_table::verify_divined_table_rows::secret_input_for_rows;
use crate::verifier::master_table::verify_table_rows::ColumnType;
use crate::verifier::master_table::verify_table_rows::VerifyTableRows;
use crate::verifier::master_table::zerofiers_inverse::ZerofiersInverse;
use crate::verifier::obligations::ObligationRounds;
use crate::verifier::out_of_domain_points::OodPoint;
use crate::verifier::out_of_domain_points::OutOfDomainPoints;
use crate::verifier::plonk::air_inputs::AppendRegion;
use crate::verifier::plonk::air_inputs::record;
use crate::verifier::plonk::deferred;
use crate::verifier::plonk::deferred::DEEP_ROW;
use crate::verifier::plonk::deferred::NUM_SEGMENT_WEIGHTS;
use crate::verifier::plonk::deferred::REVEALED;
use crate::verifier::sample_outside_base_field::SampleScalarOutsideBaseField;
use crate::verifier::stir;
use crate::verifier::stir::DeriveStirFromStark;
use crate::verifier::stir::ProofHints;
use crate::verifier::vm_proof_iter::dequeue_next_as::DequeueNextAs;
use crate::verifier::vm_proof_iter::drop::Drop;
use crate::verifier::vm_proof_iter::new::New;
use itertools::Itertools;
use triton_vm::table::master_table::merkle_leaf;

/// The number of proof items in each full round of STIR.
pub(crate) const NUM_PROOF_ITEMS_PER_LDT_ROUND: usize = 3;

/// The number of proof items outside the full rounds of STIR: 16 outside STIR,
/// plus STIR's initial Merkle root, final polynomial, and final response.
pub(crate) const NUM_PROOF_ITEMS_EXCLUDING_LDT_ROUNDS: usize = 19;

/// Verify a STARK proof.
///
/// Verify a STARK proof located in memory. Assumes the nondeterministic digests
/// stream has been updated with the digests extracted from the proof using
/// [`update_nondeterminism`](Self::update_nondeterminism), and that the
/// [proof hints](Self::proof_hints) lie in memory at `*proof_hints`, in page 0.
/// Crashes the VM if the proof is invalid.
///
/// Stack signature:
///  - BEFORE: _ *claim *proof *proof_hints
///  - AFTER:  _
#[derive(Debug, Copy, Clone)]
pub struct StarkVerify {
    stark: Stark,
    memory_layout: MemoryLayout,

    /// Whether the verifier defers the AIR: instead of checking the AIR
    /// relation, it writes the relation's input to a record, see
    /// [`plonk::air_inputs`](super::plonk::air_inputs), whose address is a
    /// fourth argument.
    defer_air: bool,
}

impl StarkVerify {
    const LOG2_PADDED_HEIGHT_TOO_LARGE: i128 = 238;
    const LOG2_PADDED_HEIGHT_TOO_SMALL: i128 = 239;

    pub fn new_with_static_layout(stark: Stark) -> Self {
        Self {
            stark,
            memory_layout: MemoryLayout::conventional_static(),
            defer_air: false,
        }
    }

    pub fn new_with_dynamic_layout(stark: Stark) -> Self {
        Self {
            stark,
            memory_layout: MemoryLayout::conventional_dynamic(),
            defer_air: false,
        }
    }
    /// The words of memory that this snippet reads at `*proof_hints` when it
    /// verifies the given (claim, proof) pair. The caller writes them to memory
    /// with [`ProofHints::write_to_memory`], anywhere in page 0, and passes
    /// their address.
    /// The verifier that defers the AIR: it takes the address of a record
    /// as a fourth argument, `_ *claim *proof *proof_hints *air_record`, and
    /// writes the input of the AIR relation there instead of checking the
    /// relation, see [`plonk::air_inputs`](super::plonk::air_inputs). It
    /// accepts a proof if the Rust verifier accepts it or if only the AIR
    /// relation fails; the caller must check the relation.
    pub fn deferring_air(mut self) -> Self {
        self.defer_air = true;
        self
    }

    pub fn proof_hints(&self, proof: &Proof, claim: &Claim) -> ProofHints {
        self.replay_rust_verifier_transcript(proof, claim).1
    }

    /// The number of nondeterministic digests that will be
    /// consumed when this snippet verifies the given (claim, proof) pair.
    ///
    /// The number depends on the claim, because the low-degree test reads one
    /// authentication path per distinct folded index, and the indices are
    /// sampled from a transcript that starts with the claim.
    pub fn number_of_nondeterministic_digests_consumed(
        &self,
        proof: &Proof,
        claim: &Claim,
    ) -> usize {
        self.extract_nondeterministic_digests(proof, claim).len()
    }

    /// Prepares the non-determinism for verifying a STARK proof. Specifically,
    /// extracts the digests for traversing authentication paths and appends them
    /// to nondeterministic digests. Leaves memory intact: the
    /// [proof hints](Self::proof_hints) are the caller's to place.
    pub fn update_nondeterminism(
        &self,
        nondeterminism: &mut NonDeterminism,
        proof: &Proof,
        claim: &Claim,
    ) {
        let (mut digests, _, _, mut tokens) = self.replay_rust_verifier_transcript(proof, claim);
        nondeterminism.digests.append(&mut digests);
        nondeterminism.individual_tokens.append(&mut tokens);
    }

    fn extract_nondeterministic_digests(&self, proof: &Proof, claim: &Claim) -> Vec<Digest> {
        self.replay_rust_verifier_transcript(proof, claim).0
    }

    /// Replay the proof-stream operations of the Rust verifier, `Verifier::verify`,
    /// in the same order. Returns the digests that the tasm verifier reads from
    /// `NonDeterminism`, the proof hints, and the sponge
    /// state at the end
    /// of the transcript, which is the sponge state in which the Rust verifier ends
    /// on an accepted proof.
    fn replay_rust_verifier_transcript(
        &self,
        proof: &Proof,
        claim: &Claim,
    ) -> (Vec<Digest>, ProofHints, Tip5, Vec<BFieldElement>) {
        fn extract_paths(
            indices: Vec<usize>,
            leafs: Vec<Digest>,
            tree_height: u32,
            authentication_structure: Vec<Digest>,
        ) -> Vec<Vec<Digest>> {
            let indexed_leafs = indices.into_iter().zip(leafs).collect();
            MerkleTreeInclusionProof {
                tree_height,
                indexed_leafs,
                authentication_structure,
            }
            .into_authentication_paths()
            .unwrap()
        }

        // We do need to carefully update the sponge state because otherwise
        // we end up sampling indices that generate different authentication
        // paths.
        let mut proof_stream = ProofStream::try_from(proof).unwrap();
        proof_stream.alter_fiat_shamir_state_with(claim);
        let log2_padded_height = proof_stream
            .dequeue()
            .unwrap()
            .try_into_log2_padded_height()
            .unwrap();

        // Main-table Merkle root
        let _main_table_root = proof_stream
            .dequeue()
            .unwrap()
            .try_into_merkle_root()
            .unwrap();

        // Auxiliary challenge weights
        let _challenges = proof_stream.sample_scalars(Challenges::SAMPLE_COUNT);

        // Auxiliary-table Merkle root
        let _aux_mt_root = proof_stream
            .dequeue()
            .unwrap()
            .try_into_merkle_root()
            .unwrap();

        // Quotient codeword weights: one indeterminate (univariate batching)
        proof_stream.sample_scalars(1);

        // Quotient codeword Merkle root
        let _quotient_root = proof_stream
            .dequeue()
            .unwrap()
            .try_into_merkle_root()
            .unwrap();

        // Out-of-domain point current row
        let _out_of_domain_point_curr_row = Stark::sample_out_of_domain_point(&mut proof_stream);

        // Six out-of-domain values
        proof_stream
            .dequeue()
            .unwrap()
            .try_into_out_of_domain_main_row()
            .unwrap();
        proof_stream
            .dequeue()
            .unwrap()
            .try_into_out_of_domain_aux_row()
            .unwrap();
        proof_stream
            .dequeue()
            .unwrap()
            .try_into_out_of_domain_main_row()
            .unwrap();
        proof_stream
            .dequeue()
            .unwrap()
            .try_into_out_of_domain_aux_row()
            .unwrap();
        proof_stream
            .dequeue()
            .unwrap()
            .try_into_out_of_domain_quot_segments()
            .unwrap();
        proof_stream
            .dequeue()
            .unwrap()
            .try_into_out_of_domain_quot_segments()
            .unwrap();

        // `beqd_weights`
        proof_stream.sample_scalars(3);

        // obligations: the paths of the fold rounds
        let stir = stir::stir_for(&self.stark, log2_padded_height);
        let obligation_check = self
            .stark
            .verify_obligation_rounds(&claim.obligations, &mut proof_stream, &stir)
            .unwrap();
        let paths = |openings: Vec<MerkleTreeInclusionProof>| {
            openings
                .into_iter()
                .flat_map(|opening| opening.into_authentication_paths().unwrap())
                .collect::<Vec<_>>()
        };
        let round_paths = obligation_check
            .as_ref()
            .map_or(vec![], |check| paths(check.round_openings().to_vec()));

        // STIR digests
        let (stir_digests, stir_hints, postscript) =
            stir::extract_nondeterminism(&stir, &mut proof_stream);
        let indices = postscript.first_round_indices().to_vec();
        let tree_height = stir.initial_domain().len().ilog2();

        // main
        let main_table_rows = proof_stream
            .dequeue()
            .unwrap()
            .try_into_master_main_table_rows()
            .unwrap();
        let main_authentication_structure = proof_stream
            .dequeue()
            .unwrap()
            .try_into_authentication_structure()
            .unwrap();
        let main_words = main_table_rows
            .iter()
            .map(|row| row.to_vec())
            .collect::<Vec<_>>();
        let main_tree_auth_paths = extract_paths(
            indices.clone(),
            main_words.iter().map(|w| Tip5::hash_varlen(w)).collect(),
            tree_height,
            main_authentication_structure,
        );

        // aux
        let aux_table_rows = proof_stream
            .dequeue()
            .unwrap()
            .try_into_master_aux_table_rows()
            .unwrap();
        let aux_authentication_structure = proof_stream
            .dequeue()
            .unwrap()
            .try_into_authentication_structure()
            .unwrap();
        let aux_words = aux_table_rows
            .iter()
            .map(|row| row.iter().flat_map(|x| x.coefficients).collect::<Vec<_>>())
            .collect::<Vec<_>>();
        let aux_tree_auth_paths = extract_paths(
            indices.clone(),
            aux_words.iter().map(|w| merkle_leaf(w)).collect(),
            tree_height,
            aux_authentication_structure,
        );

        // quotient
        let quot_table_rows = proof_stream
            .dequeue()
            .unwrap()
            .try_into_quot_segments_elements()
            .unwrap();
        let quot_authentication_structure = proof_stream
            .dequeue()
            .unwrap()
            .try_into_authentication_structure()
            .unwrap();
        let quot_tree_auth_paths = extract_paths(
            indices.clone(),
            quot_table_rows.iter().map(Tip5::hash).collect(),
            tree_height,
            quot_authentication_structure,
        );

        // obligations: the paths of the openings of the committed words, and
        // their rows, column by column, as secret input
        let mut opened_rows = vec![];
        let opening_paths = obligation_check.map_or(vec![], |check| {
            let mut items = proof_stream.clone();
            let openings = check.read_openings(&mut proof_stream, &indices).unwrap().1;
            for _ in &openings {
                let values = items
                    .dequeue()
                    .unwrap()
                    .try_into_obligation_values()
                    .unwrap();
                items.dequeue().unwrap();
                let width = values.len() / indices.len();
                opened_rows.extend(
                    values
                        .chunks(width)
                        .map(|row| row.iter().flat_map(|x| x.coefficients).collect::<Vec<_>>()),
                );
            }
            paths(openings)
        });

        let stark_digests = [
            main_tree_auth_paths,
            aux_tree_auth_paths,
            quot_tree_auth_paths,
            round_paths,
            opening_paths,
        ]
        .concat()
        .concat();

        (
            [stir_digests, stark_digests].concat(),
            stir_hints,
            proof_stream.sponge,
            [
                secret_input_for_rows(&main_words, ColumnType::Main),
                secret_input_for_rows(&aux_words, ColumnType::Aux),
                secret_input_for_rows(&opened_rows, ColumnType::Aux),
            ]
            .concat(),
        )
    }
}

impl BasicSnippet for StarkVerify {
    fn parameters(&self) -> Vec<(DataType, String)> {
        let claim_type = DataType::StructRef(claim_type());
        vec![
            (claim_type, "claim".to_string()),
            (DataType::VoidPointer, "*proof".to_string()),
            (DataType::VoidPointer, "*proof_hints".to_string()),
        ]
        .into_iter()
        .chain(
            self.defer_air
                .then(|| (DataType::VoidPointer, "*air_record".to_string())),
        )
        .collect()
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        vec![]
    }

    fn entrypoint(&self) -> String {
        let memory_layout_category = self.memory_layout.label_friendly_name();
        let defer = if self.defer_air { "_defer_air" } else { "" };
        format!("tasmlib_verifier_stark_verify_{memory_layout_category}{defer}")
    }

    fn code(&self, library: &mut Library) -> Vec<LabelledInstruction> {
        const NUM_DEEP_CODEWORD_COMPONENTS: usize = 4;
        const NUM_OOD_ROWS_WO_QUOTIENT: u32 = 4;

        let entrypoint = self.entrypoint();

        let proof_to_vm_proof_iter = library.import(Box::new(New));
        let drop_vm_proof_iter = library.import(Box::new(Drop));

        let obligation_flag = library.kmalloc(1).write_address();
        let obligations = ObligationRounds {
            stark: self.stark,
            flag: obligation_flag,
        };
        let obligation_rounds = library.import(Box::new(obligations));
        let store_claim_for_obligations = obligations.store_claim_label();
        let obligation_openings = obligations.openings_label();
        let obligation_term = obligations.term_label();

        let ood_curr_row_main_and_aux_value_pointer_alloc =
            library.kmalloc(EXTENSION_DEGREE.try_into().unwrap());
        let ood_next_row_main_and_aux_value_pointer_alloc =
            library.kmalloc(EXTENSION_DEGREE.try_into().unwrap());
        let ood_curr_row_quotient_segment_value_for_p_pointer_alloc =
            library.kmalloc(EXTENSION_DEGREE.try_into().unwrap());
        let ood_curr_row_quotient_segment_value_for_r_pointer_alloc =
            library.kmalloc(EXTENSION_DEGREE.try_into().unwrap());

        let ood_curr_row_quot_segments_for_p_pointer_alloc = library.kmalloc(1);
        let ood_curr_row_quot_segments_for_r_pointer_alloc = library.kmalloc(1);

        let instantiate_fiat_shamir_with_claim =
            library.import(Box::new(InstantiateFiatShamirWithClaim));
        let next_as_log_2_padded_height = library.import(Box::new(DequeueNextAs {
            proof_item: ProofItemVariant::Log2PaddedHeight,
        }));
        let next_as_merkleroot = library.import(Box::new(DequeueNextAs {
            proof_item: ProofItemVariant::MerkleRoot,
        }));
        let next_as_outofdomainmainrow = library.import(Box::new(DequeueNextAs {
            proof_item: ProofItemVariant::OutOfDomainMainRow,
        }));
        let next_as_outofdomainauxrow = library.import(Box::new(DequeueNextAs {
            proof_item: ProofItemVariant::OutOfDomainAuxRow,
        }));
        let next_as_outofdomainquotientsegments = library.import(Box::new(DequeueNextAs {
            proof_item: ProofItemVariant::OutOfDomainQuotientSegments,
        }));
        let next_as_maintablerows = library.import(Box::new(DequeueNextAs {
            proof_item: ProofItemVariant::MasterMainTableRows,
        }));
        let next_as_authentication_path = library.import(Box::new(DequeueNextAs {
            proof_item: ProofItemVariant::AuthenticationStructure,
        }));
        let next_as_auxtablerows = library.import(Box::new(DequeueNextAs {
            proof_item: ProofItemVariant::MasterAuxTableRows,
        }));
        let next_as_quotient_segment_elements = library.import(Box::new(DequeueNextAs {
            proof_item: ProofItemVariant::QuotientSegmentsElements,
        }));
        let derive_stir_parameters =
            library.import(Box::new(DeriveStirFromStark { stark: self.stark }));
        let stir_parameter = |offset: usize| triton_asm!(addi { offset });
        let num_collinearity_checks_field = stir_parameter(stir::param::NUM_FIRST_ROUND_QUERIES);
        let domain_length_field = stir_parameter(stir::param::DOMAIN_LENGTH);
        let domain_offset_field = stir_parameter(stir::param::DOMAIN_OFFSET);
        let domain_generator_field = stir_parameter(stir::param::DOMAIN_GENERATOR);

        let fri_verify = library.import(stir::stir_verify_for_mode(&self.stark, self.defer_air));

        let get_challenges = library.import(Box::new(
            challenges::new_generic_dyn_claim::NewGenericDynClaim::tvm_challenges(
                self.memory_layout.challenges_pointer(),
            ),
        ));
        let sample_quotient_codeword_weights =
            library.import(Box::new(SampleScalarsStaticLengthDynMalloc {
                num_elements: 1,
            }));
        let domain_generator = library.import(Box::new(PrimitiveRootOfUnity));
        // α, sampled again until α^k lies outside the base field, as
        // `Stark::sample_out_of_domain_point` samples it
        const _: () = assert!(NUM_QUOTIENT_SEGMENTS.is_power_of_two());
        let sample_scalar_one = library.import(Box::new(SampleScalarOutsideBaseField {
            log2_power: NUM_QUOTIENT_SEGMENTS.ilog2(),
        }));
        let calculate_out_of_domain_points = library.import(Box::new(OutOfDomainPoints));
        // `DivideOutZerofiers` imports `ZerofiersInverse` with its own address,
        // and the library imports a snippet once, so the verifier that defers
        // the AIR, which imports `ZerofiersInverse` itself, imports neither.
        let (divide_out_zerofiers, inner_product_quotient_summands) = if self.defer_air {
            (String::new(), String::new())
        } else {
            (
                library.import(Box::new(DivideOutZerofiers)),
                library.import(Box::new(HornerOfXfes {
                    length: MasterAuxTable::NUM_CONSTRAINTS,
                })),
            )
        };
        let horner_evaluation_of_ood_curr_row_quot_segments =
            library.import(Box::new(HornerEvaluation {
                num_coefficients: NUM_QUOTIENT_SEGMENTS,
            }));
        let sample_beqd_weights = library.import(Box::new(SampleScalarsStaticLengthDynMalloc {
            num_elements: 3,
        }));
        const QUOT_SLOT: usize = MasterMainTable::NUM_COLUMNS + MasterAuxTable::NUM_COLUMNS;
        const R_SLOT: usize =
            QUOT_SLOT + NUM_RANDOMIZED_QUOTIENT_SEGMENTS + NUM_DEEP_CODEWORD_COMPONENTS;
        let leaf_alpha = library.kmalloc(EXTENSION_DEGREE as u32);
        let main_start = library.kmalloc(EXTENSION_DEGREE as u32);
        let beqd_powers = [
            write_powers(
                2,
                QUOT_SLOT + NUM_RANDOMIZED_QUOTIENT_SEGMENTS,
                NUM_DEEP_CODEWORD_COMPONENTS,
            ),
            // The quotient-segment weights with the DEEP weights folded in,
            // negated, so that the inner products with the quotient segments
            // come out as the DEEP values need them: −γ²·β^i for the point p
            // and −γ³·β^(i+1) for the point r, for i < 4.
            triton_asm!(
                dup 0 addi {3 * 2 + 2} read_mem 3 pop 1
                dup 2 dup 2 dup 2 xx_mul
                push -1 xb_mul
                // _ *ws [−γ²]
            ),
            write_powers_times_top(1, QUOT_SLOT, NUM_QUOTIENT_SEGMENTS),
            triton_asm!(
                dup 0 addi {3 * 2 + 2} read_mem 3 pop 1
                dup 2 dup 2 dup 2 dup 2 dup 2 dup 2 xx_mul xx_mul
                dup 3 addi {3 + 2} read_mem 3 pop 1 xx_mul
                push -1 xb_mul
                // _ *ws [−γ³·β]
            ),
            write_powers_times_top(1, R_SLOT, NUM_QUOTIENT_SEGMENTS),
            write_alpha_powers(),
            write_leaf_weights(main_start.write_address()),
            triton_asm!(
                dup 0 addi 2 read_mem 3 pop 1
                push {leaf_alpha.write_address()} write_mem 3 pop 1
            ),
        ]
        .concat();
        let verify_main_table_rows = library.import(Box::new(VerifyDivinedTableRows {
            column_type: ColumnType::Main,
            alpha_address: leaf_alpha.write_address(),
            main_start_address: main_start.write_address(),
        }));
        let verify_aux_table_rows = library.import(Box::new(VerifyDivinedTableRows {
            column_type: ColumnType::Aux,
            alpha_address: leaf_alpha.write_address(),
            main_start_address: main_start.write_address(),
        }));
        let verify_quotient_segments = library.import(Box::new(VerifyTableRows {
            column_type: ColumnType::Quotient,
        }));
        let inner_product_three_rows_with_weights_xfe_main =
            library.import(Box::new(HornerOfTwoRows));
        let inner_product_4_xfes = library.import(Box::new(InnerProductOfXfes { length: 4 }));
        let quotient_segment_codeword_weights_from_be_weights = triton_asm!(
            // _ *beqd_ws

            addi {(MasterMainTable::NUM_COLUMNS + MasterAuxTable::NUM_COLUMNS) * EXTENSION_DEGREE}
            // _ *quotient_segment_weights
        );
        // from the quotient-segment weights for p to those for r
        const R_WEIGHTS_OFFSET: usize =
            (NUM_RANDOMIZED_QUOTIENT_SEGMENTS + NUM_DEEP_CODEWORD_COMPONENTS) * EXTENSION_DEGREE;
        let deep_codeword_weights_read_address = |n: usize| {
            assert!(n < NUM_DEEP_CODEWORD_COMPONENTS);
            triton_asm!(
                // _ *beqd_ws

                addi {(MasterMainTable::NUM_COLUMNS + MasterAuxTable::NUM_COLUMNS + NUM_RANDOMIZED_QUOTIENT_SEGMENTS + n) * EXTENSION_DEGREE + {EXTENSION_DEGREE - 1}}
                // _ *deep_codeword_weight[n]_last_word
            )
        };

        let dequeue_four_ood_rows = triton_asm! {
            // _ *proof_iter
            dup 0
            call {next_as_outofdomainmainrow}
            hint out_of_domain_curr_main_row: Pointer = stack[0]

            dup 1
            call {next_as_outofdomainauxrow}
            hint out_of_domain_curr_aux_row: Pointer = stack[0]

            dup 2
            call {next_as_outofdomainmainrow}
            hint out_of_domain_next_main_row: Pointer = stack[0]

            dup 3
            call {next_as_outofdomainauxrow}
            hint out_of_domain_next_aux_row: Pointer = stack[0]
            // _ *proof_iter *curr_main *curr_aux *next_main *next_aux
        };

        // BEFORE:
        // _ *p_iter - - - *quot_cw_ws - dom_gen [out_of_domain_curr_row] trace_domain_len *proof_iter *curr_main *curr_aux *next_main *next_aux
        // AFTER:
        // _ *p_iter - - - *quot_cw_ws - dom_gen [out_of_domain_curr_row] trace_domain_len *air_evaluation_result
        // The pieces of the verifier that defers the AIR; see
        // `plonk::air_inputs::record` for the record they write.
        let air_record_alloc = self.defer_air.then(|| library.kmalloc(1));
        let load_air_record = |offset: usize| {
            // without deferral, the code that reads it is built but dropped
            let address = air_record_alloc.map_or(bfe!(0), |a| a.read_address());
            triton_asm!(push {address} read_mem 1 pop 1 addi {offset})
        };
        let store_air_record = match air_record_alloc {
            Some(alloc) => triton_asm!(push {alloc.write_address()} write_mem 1 pop 1),
            None => vec![],
        };
        let ood_pointers_alloc = library.kmalloc(NUM_OOD_ROWS_WO_QUOTIENT);
        let proof_hints_alloc = library.kmalloc(1);
        let evaluate_air_and_store_ood_pointers = match self.memory_layout {
            _ if self.defer_air => triton_asm! {
                // _ ... trace_domain_len *proof_iter *curr_main *curr_aux *next_main *next_aux
                dup 3 dup 3 dup 3 dup 3
                push {ood_pointers_alloc.write_address()}
                write_mem {ood_pointers_alloc.num_words()}
                pop 1
                dup 3 dup 3 dup 3 dup 3
                {&load_air_record(record::ROW_POINTERS)}
                write_mem 4 pop 1
                pop 5
                push 0
                // _ ... trace_domain_len 0
            },
            MemoryLayout::Static(static_layout) => {
                let static_eval =
                    library.import(Box::new(AirConstraintEvaluation::new_static(static_layout)));
                triton_asm! {
                    push {ood_pointers_alloc.write_address()}
                    write_mem {ood_pointers_alloc.num_words()}

                    pop 2
                    // _ ... trace_domain_len

                    call {static_eval}
                    // _ ... trace_domain_len *air_evaluation_result
                }
            }
            MemoryLayout::Dynamic(dynamic_layout) => {
                let dynamic_eval = library.import(Box::new(AirConstraintEvaluation::new_dynamic(
                    dynamic_layout,
                )));
                triton_asm! {
                    // store pointers to static memory
                    dup 3
                    dup 3
                    dup 3
                    dup 3
                    push {ood_pointers_alloc.write_address()}
                    write_mem {ood_pointers_alloc.num_words()}
                    pop 1
                    // _ ... trace_domain_len *proof_iter *curr_main *curr_aux *next_main *next_aux

                    call {dynamic_eval}
                    // _ ... trace_domain_len *proof_iter *air_evaluation_result

                    pick 1 pop 1
                    // _ ... trace_domain_len *air_evaluation_result
                }
            }
        };

        let put_ood_row_pointers_back_on_stack = triton_asm! {
            // _
            push {ood_pointers_alloc.read_address()}
            read_mem {ood_pointers_alloc.num_words()}
            pop 1

            // _ *curr_main *curr_aux *next_main *next_aux
        };

        let challenges_ptr = self.memory_layout.challenges_pointer();

        let assert_top_two_xfes_eq = triton_asm!(
            // _ y2 y1 y0 x2 x1 x0
            pick 3
            eq
            assert error_id 230

            // _ y2 y1 x2 x1
            pick 2
            eq
            assert error_id 231

            // _ y2 x2
            eq
            assert error_id 232

            // _
        );

        let zerofiers_inverse_alloc = self
            .defer_air
            .then(|| library.kmalloc(ZerofiersInverse::array_size().try_into().unwrap()));
        let divide_out_zerofiers = match zerofiers_inverse_alloc {
            // _ *air_evaluation_result [out_of_domain_curr_row] trace_domain_len dom_gen
            // -> _ *air_evaluation_result
            Some(alloc) => {
                let zerofiers_inverse = library.import(Box::new(ZerofiersInverse {
                    zerofiers_inverse_write_address: alloc.write_address(),
                }));
                triton_asm!(
                    call {zerofiers_inverse}
                    push {alloc.write_address() + bfe!(11)}
                    read_mem 5 read_mem 5 read_mem 2 pop 1
                    {&load_air_record(record::ZEROFIER_INVERSES)}
                    write_mem 5 write_mem 5 write_mem 2 pop 1
                )
            }
            None => triton_asm!(call {
                divide_out_zerofiers
            }),
        };
        // _ [sum_of_evaluated_out_of_domain_quotient_segments] *quot_cw_ws *quotient_summands -> _
        let check_quotient = if self.defer_air {
            let copy_challenges = (0..3 * Challenges::COUNT)
                .step_by(5)
                .flat_map(|w| {
                    let n = (3 * Challenges::COUNT - w).min(5);
                    triton_asm!(
                        push {challenges_ptr + bfe!((w + n - 1) as u64)}
                        read_mem {n} pop 1
                        pick {n}
                        write_mem {n}
                    )
                })
                .collect::<Vec<_>>();
            triton_asm!(
                pop 1
                addi 2 read_mem 3 pop 1
                {&load_air_record(record::ALPHA)} write_mem 3 pop 1
                {&load_air_record(record::QUOTIENT_VALUE)} write_mem 3 pop 1
                {&load_air_record(record::CHALLENGES)}
                {&copy_challenges}
                pop 1
            )
        } else {
            triton_asm!(
                call {inner_product_quotient_summands}
                {&assert_top_two_xfes_eq}
            )
        };
        // The verifier that defers the AIR also defers the DEEP check of each
        // query, the term of the obligations and the arithmetic of the STIR
        // leaves to the PLONK circuit, see `plonk::deferred`. Its main loop
        // writes the batched opened rows and the point of each query to a
        // buffer, and the verifier lists the inputs of these checks as
        // regions of the record.
        let defer = self.defer_air;
        let dyn_malloc = library.import(Box::new(DynMalloc));
        let deep_buffer = library.kmalloc(1);
        let deep_cursor = library.kmalloc(1);
        let num_queries_alloc = library.kmalloc(1);
        let revealed_alloc = library.kmalloc(1);
        // Without deferral, the code that calls it is built but dropped.
        let append_region = if defer {
            library.import(Box::new(AppendRegion))
        } else {
            "unused_append_region".to_string()
        };
        let obligation_term_scalars = obligations.term_scalars_label();
        let obligation_term_regions = obligations.term_regions_label();
        let record = |offset: usize| load_air_record(offset);
        let scalar_address = |i: usize| record(record::SCALARS + 3 * i);
        let if_defer = |code: Vec<LabelledInstruction>| if defer { code } else { vec![] };
        let qrow = NUM_RANDOMIZED_QUOTIENT_SEGMENTS * EXTENSION_DEGREE;

        // _ *clm *p_iter log_2_padded_height *fri
        let defer_key = if_defer(triton_asm!(
            dup 1 push 16 mul {&record(record::KEY)} write_mem 1 pop 1
            push 0 {&record(record::NUM_REGIONS)} write_mem 1 pop 1
        ));
        // _ … *fri (6 words) *b_mr: the term's scalars and the region of the
        // scalars, which comes first
        let defer_before_stir = if_defer(triton_asm!(
            {&record(0)} call {obligation_term_scalars}
            {&record(record::SCALARS)}
            dup 8 addi {stir::param::NUM_ROUNDS} read_mem 1 pop 1
            push 4 mul addi {deferred::scalar::FIXED + 1}
            dup 0 push 1 {&record(0)} call {append_region}
        ));
        let stir_record_argument = if_defer(record(0));
        let store_revealed = if_defer(triton_asm!(
            dup 0 push {revealed_alloc.write_address()} write_mem 1 pop 1
        ));
        let store_num_queries = if_defer(triton_asm!(
            dup 0 push {num_queries_alloc.write_address()} write_mem 1 pop 1
        ));
        let load = |alloc: StaticAllocation| triton_asm!(push {alloc.read_address()} read_mem {alloc.num_words()} pop 1);
        let before_main_loop = if_defer(triton_asm!(
            call {dyn_malloc}
            dup 0 push {deep_buffer.write_address()} write_mem 1 pop 1
            {&load(num_queries_alloc)} addi -1 push {DEEP_ROW} mul add
            push {deep_cursor.write_address()} write_mem 1 pop 1
        ));
        let deferred_main_loop_body = triton_asm!(
            // _ fri_gen domain_offset *etrow_end *etrow *btrow *qseg_elem *fri_revealed_idx *beqd_ws *oodpnts
            pick 2 read_mem 1 place 3
            dup 9 pow dup 8 mul push -1 mul
            // _ … *beqd_ws *oodpnts x
            // the batched value of both rows, which the row verification
            // left in the first words of the auxiliary row's slot
            pick 6 addi 2 read_mem 3
            addi {1 - (EXTENSION_DEGREE * MasterAuxTable::NUM_COLUMNS) as i64}
            place 9
            // _ … *beqd_ws *oodpnts x [batched]
            {&load(deep_cursor)}
            write_mem 4
            addi {-2 * DEEP_ROW as i64}
            push {deep_cursor.write_address()} write_mem 1 pop 1
            pick 4 addi {-bfe!(MasterMainTable::NUM_COLUMNS)} place 4
            pick 3 addi {-bfe!(qrow)} place 3
            pick 2 addi {-bfe!(EXTENSION_DEGREE)} place 2
        );
        // _ fri_gen domain_offset *etrow_end *etrow_end *btrows_elem *qseg_elem *fri_revealed_elem *beqd_ws *oodpnts
        let copy_xfe = |source: Vec<LabelledInstruction>, i: usize| triton_asm!({&source} {&scalar_address(i)} write_mem 3 pop 1);
        let copy_words = |words: usize, i: usize| {
            // _ *first_word → _
            let reads = (0..words)
                .collect_vec()
                .chunks(5)
                .map(|c| format!("read_mem {}", c.len()))
                .join(" ");
            let writes = reads.replace("read", "write");
            let reads = triton_asm!({ reads });
            let writes = triton_asm!({ writes });
            triton_asm!(addi {words - 1} {&reads} pop 1 {&scalar_address(i)} {&writes} pop 1)
        };
        let read_alloc = |alloc: StaticAllocation| triton_asm!(push {alloc.read_address()} read_mem {alloc.num_words()} pop 1);
        let after_main_loop = if_defer(triton_asm!(
            {&load(deep_buffer)}
            {&load(num_queries_alloc)} push {DEEP_ROW} mul
            dup 0 push 0 {&record(0)} call {append_region}
            dup 3 addi {qrow}
            {&load(num_queries_alloc)} push {NUM_RANDOMIZED_QUOTIENT_SEGMENTS} mul
            dup 0 push 1 {&record(0)} call {append_region}
            {&load(revealed_alloc)} addi 1
            {&load(num_queries_alloc)} push {REVEALED} mul
            dup 0 push 0 {&record(0)} call {append_region}
            {&record(0)} call {obligation_term_regions}

            {&copy_xfe(triton_asm!(dup 0 {&OutOfDomainPoints::read_ood_point(OodPoint::CurrentRow)}), deferred::scalar::XI)}
            {&copy_xfe(triton_asm!(dup 0 {&OutOfDomainPoints::read_ood_point(OodPoint::NextRow)}), deferred::scalar::XI_NEXT)}
            {&copy_xfe(triton_asm!(dup 0 {&OutOfDomainPoints::read_ood_point(OodPoint::CurrentRowPowNumSegments)}), deferred::scalar::P)}
            {&copy_xfe(triton_asm!(dup 0 {&OutOfDomainPoints::read_ood_point(OodPoint::CurrentRowTimesZetaPowNumSegments)}), deferred::scalar::R)}
            {&copy_xfe(read_alloc(ood_curr_row_main_and_aux_value_pointer_alloc), deferred::scalar::B_CURR)}
            {&copy_xfe(read_alloc(ood_next_row_main_and_aux_value_pointer_alloc), deferred::scalar::B_NEXT)}
            {&copy_xfe(read_alloc(ood_curr_row_quotient_segment_value_for_p_pointer_alloc), deferred::scalar::Q_P)}
            {&copy_xfe(read_alloc(ood_curr_row_quotient_segment_value_for_r_pointer_alloc), deferred::scalar::Q_R)}
            {&copy_xfe(triton_asm!(dup 1 {&deep_codeword_weights_read_address(1)} read_mem 3 pop 1), deferred::scalar::W_NEXT)}
            dup 1 {&quotient_segment_codeword_weights_from_be_weights}
            {&copy_words(3 * NUM_SEGMENT_WEIGHTS, deferred::scalar::W_P)}
            dup 1 {&quotient_segment_codeword_weights_from_be_weights} addi {R_WEIGHTS_OFFSET}
            {&copy_words(3 * NUM_SEGMENT_WEIGHTS, deferred::scalar::W_R)}
        ));

        let main_loop_label = format!("{entrypoint}_main_loop");
        let main_loop_body = triton_asm!(
            //                                                        (u32, XFieldElement)
            // _ fri_gen domain_offset *etrow_end *etrow *btrow *qseg_elem *fri_revealed_idx *beqd_ws *oodpnts
            // Calculate `current_fri_domain_value`
            pick 2
            read_mem 1
            place 3
            // _ fri_gen domain_offset *etrow_end *etrow *btrow *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts fri_idx

            dup 9
            pow
            dup 8
            mul
            // domain_offset is stored negated
            hint neg_fri_domain_point = stack[0]
            // _ fri_gen domain_offset *etrow_end *etrow *btrow *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt)


            // the batched value of both rows, which the row verification
            // left in the first words of the auxiliary row's slot
            pick 6 addi 2 read_mem 3
            addi {1 - (EXTENSION_DEGREE * MasterAuxTable::NUM_COLUMNS) as i64}
            place 9
            hint main_and_aux_opened_row_element: Xfe = stack[0..3]
            // _ fri_gen domain_offset *etrow_end *etrow *btrow *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [be_opnd_elem]

            // `*etrow` now points to the previous element; `*btrow` is no
            // longer read
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [be_opnd_elem]

            push -1
            xb_mul
            hint neg_main_and_aux_opened_row_element: Xfe = stack[0..3]

            // Calculate `quotient_curr_row_deep_value` for the OOD point ood^k ("p")
            dup 4
            {&OutOfDomainPoints::read_ood_point(OodPoint::CurrentRowPowNumSegments)}
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [oodp_pow_nsegs]

            dup 6
            add
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [oodp_pow_nsegs - fdom_pnt]

            x_invert
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [1/(oodp_pow_nsegs - fdom_pnt)]

            dup 8
            {&quotient_segment_codeword_weights_from_be_weights}
            dup 11
            call {inner_product_4_xfes}
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [1/(oodp_pow_nsegs - fdom_pnt)] [-inner_prod_p]

            push {ood_curr_row_quotient_segment_value_for_p_pointer_alloc.read_address()}
            read_mem {EXTENSION_DEGREE}
            pop 1
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [1/(oodp_pow_nsegs - fdom_pnt)] [-inner_prod_p] [out_of_domain_curr_row_quotient_segment_value_for_p]

            xx_add
            xx_mul
            hint quot_curr_row_deep_value_for_p: XFieldElement = stack[0..3]
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [(out_of_domain_curr_row_quotient_segment_value_for_p - inner_prod_p) / (oodp_pow_nsegs - fdom_pnt)]
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [quot_curr_row_deep_value_for_p]


            // deep_codeword_weights[2] is folded into the quotient-segment weights
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [quot_curr_row_deep_value_for_p * deep_codeword_weights[2]]
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2]


            // Calculate `quotient_curr_row_deep_value` for the OOD point (ood·ζ)^k ("r")
            dup 7
            {&OutOfDomainPoints::read_ood_point(OodPoint::CurrentRowTimesZetaPowNumSegments)}
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2] [oodp_tz_pow_nsegs]

            dup 9
            add
            x_invert
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2] [1/(oodp_tz_pow_nsegs - fdom_pnt)]

            dup 11
            {&quotient_segment_codeword_weights_from_be_weights}
            addi {R_WEIGHTS_OFFSET}
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2] [1/(oodp_tz_pow_nsegs - fdom_pnt)] *quot_ws[1]

            dup 14
            addi {EXTENSION_DEGREE}
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2] [1/(oodp_tz_pow_nsegs - fdom_pnt)] *quot_ws[1] *qseg_elem[1]

            // Update `*qseg_elem` pointer value to point to previous element
            pick 15
            addi {-bfe!(NUM_RANDOMIZED_QUOTIENT_SEGMENTS * EXTENSION_DEGREE)}
            place 15
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2] [1/(oodp_tz_pow_nsegs - fdom_pnt)] *quot_ws[1] *qseg_elem[1]

            call {inner_product_4_xfes}
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2] [1/(oodp_tz_pow_nsegs - fdom_pnt)] [-inner_prod_r]

            push {ood_curr_row_quotient_segment_value_for_r_pointer_alloc.read_address()}
            read_mem {EXTENSION_DEGREE}
            pop 1
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2] [1/(oodp_tz_pow_nsegs - fdom_pnt)] [-inner_prod_r] [out_of_domain_curr_row_quotient_segment_value_for_r]

            xx_add
            xx_mul
            hint quot_curr_row_deep_value_for_r: XFieldElement = stack[0..3]
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2] [quot_curr_row_deep_value_for_r]


            // deep_codeword_weights[3] is folded into the quotient-segment weights
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2] [dv3]

            xx_add
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2 + dv3]

            dup 7
            {&OutOfDomainPoints::read_ood_point(OodPoint::CurrentRow)}
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2 + dv3] [ood_point_curr_row]

            dup 9
            add
            x_invert
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2 + dv3] [1/(ood_point_curr_row - fdom_pnt)]

            push {ood_curr_row_main_and_aux_value_pointer_alloc.read_address()}
            read_mem {EXTENSION_DEGREE}
            pop 1
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2 + dv3] [1/(ood_point_curr_row - fdom_pnt)] [out_of_domain_curr_row_main_and_aux_value]

            dup 11
            dup 11
            dup 11
            xx_add
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2 + dv3] [1/(ood_point_curr_row - fdom_pnt)] [out_of_domain_curr_row_main_and_aux_value - be_opnd_elem]

            xx_mul
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2 + dv3] [(out_of_domain_curr_row_main_and_aux_value - be_opnd_elem)/(ood_point_curr_row - fdom_pnt)]

            // deep_codeword_weights[0] is γ^0 = 1
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2 + dv3] [deep_codeword_weights[0] * (out_of_domain_curr_row_main_and_aux_value - be_opnd_elem)/(ood_point_curr_row - fdom_pnt)]
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2 + dv3] [dv0]

            xx_add
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [-be_opnd_elem] [dv2 + dv3 + dv0]
            hint dv2_plus_dv3_plus_dv0: XFieldElement = stack[0..3]

            pick 5
            pick 5
            pick 5
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [dv2 + dv3 + dv0] [-be_opnd_elem]

            push {ood_next_row_main_and_aux_value_pointer_alloc.read_address()}
            read_mem {EXTENSION_DEGREE}
            pop 1
            xx_add
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [dv2 + dv3 + dv0] [ood_next_row_be_value - be_opnd_elem]

            dup 7
            {&OutOfDomainPoints::read_ood_point(OodPoint::NextRow)}
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [dv2 + dv3 + dv0] [ood_next_row_be_value - be_opnd_elem] [out_of_domain_point_next_row]

            dup 9
            add
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [dv2 + dv3 + dv0] [ood_next_row_be_value - be_opnd_elem] [out_of_domain_point_next_row - fdom_pnt]

            x_invert
            xx_mul
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [dv2 + dv3 + dv0] [(ood_next_row_be_value - be_opnd_elem)/(out_of_domain_point_next_row - fdom_pnt)]

            dup 8
            {&deep_codeword_weights_read_address(1)}
            read_mem {EXTENSION_DEGREE}              // read deep_codeword_weights[1]
            pop 1
            xx_mul
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [dv2 + dv3 + dv0] [deep_codeword_weights[1] * (ood_next_row_be_value - be_opnd_elem)/(out_of_domain_point_next_row - fdom_pnt)]
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [dv2 + dv3 + dv0] [dv1]

            xx_add
            hint deep_value: XFieldElement = stack[0..3]

            // add the words of the obligations, if there are any
            push {obligation_flag} read_mem 1 pop 1
            skiz call {obligation_term}
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [dv2 + dv3 + dv0 + dv1]
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts (-fdom_pnt) [deep_value]

            pick 3
            pop 1
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_xfe *beqd_ws *oodpnts [deep_value]

            pick 5
            read_mem {EXTENSION_DEGREE}
            place 8
            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_idx_prev *beqd_ws *oodpnts [deep_value] [fri_revealed_value]

            {&assert_top_two_xfes_eq}

            // _ fri_gen domain_offset *etrow_end *etrow_prev *btrow_prev *qseg_elem_prev *fri_revealed_idx_prev *beqd_ws *oodpnts
        );
        let main_loop = triton_asm!(
            // The loop goes from last index to 1st index
            // Invariant: _ num_colli fri_gen domain_offset *etrow *btrow *qseg_elem *fri_revealed_elem *beqd_ws *oodpnts
            // _ fri_gen domain_offset *etrow_end *etrow *btrow *qseg_elem *fri_revealed *beqd_ws *oodpnts
            // Runs at least once; ends when `*etrow` reaches `*etrow_end`.
            {main_loop_label}:
                {&main_loop_body}
                recurse_or_return
        );
        let main_loop = if defer {
            triton_asm!(
                {main_loop_label}:
                    {&deferred_main_loop_body}
                    recurse_or_return
            )
        } else {
            main_loop
        };

        triton_asm!(
            {entrypoint}:
                sponge_init
                {&store_air_record}
                // _ *claim *proof *proof_hints

                push {proof_hints_alloc.write_address()} write_mem 1 pop 1
                // _ *claim *proof

                call {proof_to_vm_proof_iter}
                hint proof_iter = stack[0]

                dup 1
                call {store_claim_for_obligations}

                // _ *clm *proof_iter


                /* Fiat-Shamir: Claim */
                dup 1
                call {instantiate_fiat_shamir_with_claim}
                // _ *clm *p_iter


                /* derive additional parameters */
                dup 0
                call {next_as_log_2_padded_height}
                // _ *clm *p_iter *log_2_padded_height

                read_mem 1
                pop 1
                // _ *clm *p_iter log_2_padded_height

                /* Verify log_2_padded_height <= MAX && log_2_padded_height >= MIN */
                push {stir::MAX_LOG2_PADDED_HEIGHT + 1}
                dup 1
                lt
                // _ *clm *p_iter log_2_padded_height (MAX + 1 > log_2_padded_height)

                assert error_id {Self::LOG2_PADDED_HEIGHT_TOO_LARGE}
                // _ *clm *p_iter log_2_padded_height

                push {stir::MIN_LOG2_PADDED_HEIGHT}
                dup 1
                lt
                push 0
                eq
                // _ *clm *p_iter log_2_padded_height (MIN <= log_2_padded_height)

                assert error_id {Self::LOG2_PADDED_HEIGHT_TOO_SMALL}

                dup 0
                call {derive_stir_parameters}
                hint fri = stack[0]
                // _ *clm *p_iter log_2_padded_height *fri
                {&defer_key}

                /* Replace `padded_height` with the trace domain length, which
                   all later consumers of that stack slot (trace domain
                   generator, zerofiers) actually need. The trace domain is
                   exactly half the randomized trace domain, whose length in
                   turn is the FRI domain length divided by the expansion
                   factor. Due to the lower bounds on the randomized trace
                   length, the trace domain can be longer than the padded
                   height. */
                dup 0
                {&domain_length_field}
                read_mem 1
                pop 1
                // _ *clm *p_iter log_2_padded_height *fri fri_domain_length

                push {(bfe!(2) * bfe!(1_u64 << self.stark.log2_ldt_expansion_factor)).inverse()}
                mul
                hint trace_domain_len = stack[0]
                // _ *clm *p_iter log_2_padded_height *fri trace_domain_len

                place 2
                pick 1
                pop 1
                // _ *clm *p_iter trace_domain_len *fri

                /* Fiat-Shamir 1 */
                dup 2
                call {next_as_merkleroot}
                hint b_mr = stack[0]
                // _ *clm *p_iter trace_domain_len *fri *b_mr

                swap 4
                // _ *b_mr *p_iter trace_domain_len *fri *clm

                call {get_challenges}
                // _ *b_mr *p_iter trace_domain_len *fri *challenges

                // verify that the challenges are stored at the right place
                push {challenges_ptr}
                eq
                assert error_id 233
                // _ *b_mr *p_iter trace_domain_len *fri

                dup 2
                call {next_as_merkleroot}
                hint e_mr = stack[0]
                // _ *b_mr *p_iter trace_domain_len *fri *e_mr

                call {sample_quotient_codeword_weights}
                {&write_alpha_powers()}
                // _ *b_mr *p_iter trace_domain_len *fri *e_mr *quot_cw_ws
                hint quot_codeword_weights = stack[0]

                dup 4
                call {next_as_merkleroot}
                hint quot_mr = stack[0]
                // _ *b_mr *p_iter trace_domain_len *fri *e_mr *quot_cw_ws *quot_mr


                /* sample and calculate OOD points (not rows) */
                push 0
                dup 5
                call {domain_generator}
                hint trace_domain_generator = stack[0]
                // _ *b_mr *p_iter trace_domain_len *fri *e_mr *quot_cw_ws *quot_mr dom_gen

                dup 0
                // _ *b_mr *p_iter trace_domain_len *fri *e_mr *quot_cw_ws *quot_mr dom_gen dom_gen

                call {sample_scalar_one}
                // _ *b_mr *p_iter trace_domain_len *fri *e_mr *quot_cw_ws *quot_mr dom_gen dom_gen [ood_curr_row]

                call {calculate_out_of_domain_points}
                hint out_of_domain_points = stack[0]
                // _ *b_mr *p_iter trace_domain_len *fri *e_mr *quot_cw_ws *quot_mr dom_gen *oodpnts


                /* out-of-domain quotient summands */
                push 2
                add
                read_mem {EXTENSION_DEGREE}
                push 1
                add
                // _ *b_mr *p_iter trace_domain_len *fri *e_mr *quot_cw_ws *quot_mr dom_gen [out_of_domain_curr_row] *oodpnts

                swap 9
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr dom_gen [out_of_domain_curr_row] trace_domain_len

                dup 10
                {&dequeue_four_ood_rows}
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr dom_gen [out_of_domain_curr_row] trace_domain_len *proof_iter *curr_main *curr_aux *next_main *next_aux

                {&evaluate_air_and_store_ood_pointers}
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr dom_gen [out_of_domain_curr_row] trace_domain_len *air_evaluation_result

                swap 5
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr *air_evaluation_result [out_of_domain_curr_row] trace_domain_len dom_gen

                {&divide_out_zerofiers}
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr *quotient_summands

                {&put_ood_row_pointers_back_on_stack}
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr *quotient_summands *ood_brow_curr *ood_erow_curr *odd_brow_nxt *ood_erow_nxt

                dup 10
                call {next_as_outofdomainquotientsegments}
                hint out_of_domain_quot_segments_for_p: Pointer = stack[0]
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr *quotient_summands *ood_brow_curr *ood_erow_curr *odd_brow_nxt *ood_erow_nxt *ood_quot_segments_p

                dup 0
                push {ood_curr_row_quot_segments_for_p_pointer_alloc.write_address()}
                write_mem {ood_curr_row_quot_segments_for_p_pointer_alloc.num_words()}
                pop 1

                dup 11
                call {next_as_outofdomainquotientsegments}
                hint out_of_domain_quot_segments_for_r: Pointer = stack[0]
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr *quotient_summands *ood_brow_curr *ood_erow_curr *odd_brow_nxt *ood_erow_nxt *ood_quot_segments_p *ood_quot_segments_r

                dup 0
                push {ood_curr_row_quot_segments_for_r_pointer_alloc.write_address()}
                write_mem {ood_curr_row_quot_segments_for_r_pointer_alloc.num_words()}
                pop 1


                /* Calculate the derandomized out-of-domain quotient value:
                   Horner(p_row, ood_curr_row) + Horner(r_row, ood_curr_row·ζ) */
                dup 11
                {&OutOfDomainPoints::read_ood_point(OodPoint::CurrentRow)}
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr *quotient_summands *ood_brow_curr *ood_erow_curr *odd_brow_nxt *ood_erow_nxt *ood_quot_segments_p *ood_quot_segments_r [ood_curr_row]

                push {Stark::ZETA}
                xb_mul
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr *quotient_summands *ood_brow_curr *ood_erow_curr *odd_brow_nxt *ood_erow_nxt *ood_quot_segments_p *ood_quot_segments_r [ood_curr_row·ζ]

                call {horner_evaluation_of_ood_curr_row_quot_segments}
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr *quotient_summands *ood_brow_curr *ood_erow_curr *odd_brow_nxt *ood_erow_nxt *ood_quot_segments_p [sum_r]

                pick 3
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr *quotient_summands *ood_brow_curr *ood_erow_curr *odd_brow_nxt *ood_erow_nxt [sum_r] *ood_quot_segments_p

                dup 13
                {&OutOfDomainPoints::read_ood_point(OodPoint::CurrentRow)}
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr *quotient_summands *ood_brow_curr *ood_erow_curr *odd_brow_nxt *ood_erow_nxt [sum_r] *ood_quot_segments_p [ood_curr_row]

                call {horner_evaluation_of_ood_curr_row_quot_segments}
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr *quotient_summands *ood_brow_curr *ood_erow_curr *odd_brow_nxt *ood_erow_nxt [sum_r] [sum_p]

                xx_add
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *quot_cw_ws *quot_mr *quotient_summands *ood_brow_curr *ood_erow_curr *odd_brow_nxt *ood_erow_nxt [sum_of_evaluated_out_of_domain_quotient_segments]


                /* Calculate inner product `out_of_domain_quotient_value` */
                pick 4 place 9
                pick 3 place 6
                pick 8 pick 6
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr [sum_of_evaluated_out_of_domain_quotient_segments] *quot_cw_ws *quotient_summands

                /* Verify quotient's segments, or record the quotient's value */
                {&check_quotient}
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr

                /* Fiat-shamir 2 */
                call {sample_beqd_weights}
                {&beqd_powers}
                hint beqd_weights = stack[0]
                // _ *b_mr *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *beqd_ws

                swap 10
                // _ *beqd_ws *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *b_mr


                /* Obligations */
                dup 9
                dup 8
                call {obligation_rounds}
                // _ *beqd_ws *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *b_mr


                /* FRI */
                // We need the `fri` data structure for field values later, so we preserve its pointer on the stack
                {&defer_before_stir}
                dup 9
                dup 8
                push {proof_hints_alloc.read_address()} read_mem 1 pop 1
                {&stir_record_argument}
                call {fri_verify}
                hint fri_revealed = stack[0]
                {&store_revealed}
                // _ *beqd_ws *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *b_mr *fri_revealed


                /* Dequeue main-table rows and verify against its Merkle root */
                dup 10
                call {next_as_maintablerows}
                // _ *beqd_ws *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *b_mr *fri_revealed *btrows


                dup 9
                {&num_collinearity_checks_field}
                read_mem 1
                pop 1
                // _ *beqd_ws *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *b_mr *fri_revealed *btrows num_colli
                {&store_num_queries}

                dup 10
                {&domain_length_field}
                read_mem 1
                pop 1
                // _ *beqd_ws *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *b_mr *fri_revealed *btrows num_colli dom_len

                log_2_floor
                // _ *beqd_ws *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *b_mr *fri_revealed *btrows num_colli mt_height

                pick 4
                // _ *beqd_ws *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *btrows num_colli mt_height *b_mr

                dup 4
                // _ *beqd_ws *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *btrows num_colli mt_height *b_mr *fri_revealed

                dup 4
                // _ *beqd_ws *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *btrows num_colli mt_height *b_mr *fri_revealed *btrows

                call {verify_main_table_rows}
                // _ *beqd_ws *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *btrows


                /* Dequeue and ignore main-table's authentication path */
                dup 10
                call {next_as_authentication_path}
                pop 1
                // _ *beqd_ws *p_iter *oodpnts *fri *e_mr *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *btrows

                swap 7
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *e_mr


                /* Dequeue aux-table rows and verify against its Merkle root */
                dup 10
                call {next_as_auxtablerows}
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *e_mr *etrows

                pick 1
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_nxt *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *etrows *e_mr

                dup 9
                {&num_collinearity_checks_field}
                read_mem 1
                pop 1
                dup 10
                {&domain_length_field}
                read_mem 1
                pop 1
                log_2_floor
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_next *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *etrows *e_mr num_colli mt_height

                pick 2
                dup 4
                dup 4
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_next *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *etrows num_colli mt_height *e_mr *fri_revealed *etrows

                dup 12
                // _ … *fri_revealed *etrows num_colli mt_height *e_mr *fri_revealed *etrows *btrows
                call {verify_aux_table_rows}
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_next *quot_mr *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *etrows


                /* Dequeue and ignore aux-table's authentication path */
                dup 10
                call {next_as_authentication_path}
                pop 1

                swap 5
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_next *etrows *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *quot_mr


                /* Dequeue quotient-table rows and verify against its Merkle root */
                dup 10
                call {next_as_quotient_segment_elements}
                swap 1
                dup 9
                {&num_collinearity_checks_field}
                read_mem 1
                pop 1
                dup 10
                {&domain_length_field}
                read_mem 1
                pop 1
                log_2_floor
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_next *etrows *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *qseg_elems *quot_mr num_colli mt_height

                pick 2
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_next *etrows *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *qseg_elems num_colli mt_height *quot_mr

                dup 4
                dup 4
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_next *etrows *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *qseg_elems num_colli mt_height *quot_mr *fri_revealed *qseg_elems

                call {verify_quotient_segments}
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_next *etrows *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *qseg_elems

                /* Various length asserts */
                // assert!(num_combination_codeword_checks == quotient_segment_elements.len());
                dup 8
                {&num_collinearity_checks_field}
                read_mem 1
                pop 1
                hint num_combination_codeword_checks = stack[0]
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_next *etrows *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *qseg_elems num_colli

                // assert!(num_combination_codeword_checks == revealed_fri_indices_and_elements.len())
                dup 2
                read_mem 1
                pop 1
                dup 1
                eq
                assert error_id 234
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_next *etrows *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *qseg_elems num_colli

                // assert!(num_combination_codeword_checks == main_table_rows.len());
                dup 8
                read_mem 1
                pop 1
                dup 1
                eq
                assert error_id 235

                // assert!(num_combination_codeword_checks == aux_table_rows.len())
                dup 6
                read_mem 1
                pop 1
                dup 1
                eq
                assert error_id 236

                // assert!(num_combination_codeword_checks == quotient_segment_elements.len());
                dup 1
                read_mem 1
                pop 1
                dup 1
                eq
                assert error_id 237
                // _ *beqd_ws *p_iter *oodpnts *fri *btrows *odd_brow_next *etrows *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *qseg_elems num_colli


                /* Dequeue last authentication path, and verify that p_iter ends up in consistent state */
                swap 12
                swap 11
                dup 0
                call {next_as_authentication_path}
                pop 1

                /* Openings of the obligations' words */
                dup 0
                dup 3
                call {obligation_openings}

                call {drop_vm_proof_iter}
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *odd_brow_next *etrows *ood_erow_nxt *ood_brow_curr *ood_erow_curr *fri_revealed *qseg_elems

                /* Sum out-of-domain values */
                // Goal for stack: `_ *ood_erow_curr *ood_brow_curr *beqd_ws`, preserving `*beqd_ws`.

                dup 10
                swap 2
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *odd_brow_next *etrows *ood_erow_nxt *ood_brow_curr *ood_erow_curr *beqd_ws *qseg_elems *fri_revealed

                swap 4
                swap 1
                swap 3
                swap 2
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *odd_brow_next *etrows *ood_erow_nxt *fri_revealed *qseg_elems *ood_erow_curr *ood_brow_curr *beqd_ws

                call {inner_product_three_rows_with_weights_xfe_main} // expects arguments: *aux *main *ws
                hint out_of_domain_curr_row_main_and_aux_value: XFieldElement = stack[0..3]
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *odd_brow_next *etrows *ood_erow_nxt *fri_revealed *qseg_elems [ood_curr_beval]

                push {ood_curr_row_main_and_aux_value_pointer_alloc.write_address()}
                write_mem {ood_curr_row_main_and_aux_value_pointer_alloc.num_words()}
                pop 1
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *odd_brow_next *etrows *ood_erow_nxt *fri_revealed *qseg_elems

                // Goal: `_ *ood_erow_nxt *odd_brow_next *beqd_ws`, preserving `*beqd_ws`.

                swap 2
                swap 1
                swap 4
                dup 8
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *fri_revealed *etrows *qseg_elems *ood_erow_nxt *odd_brow_next *beqd_ws

                call {inner_product_three_rows_with_weights_xfe_main}  // expects arguments: *aux *main *ws
                hint out_of_domain_next_row_main_and_aux_value: XFieldElement = stack[0..3]
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *fri_revealed *etrows *qseg_elems [ood_next_value]

                push {ood_next_row_main_and_aux_value_pointer_alloc.write_address()}
                write_mem {ood_next_row_main_and_aux_value_pointer_alloc.num_words()}
                pop 1
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *fri_revealed *etrows *qseg_elems

                // Goal: `_ *quotient_segment_codeword_weights *ood_curr_row_quot_segments_p`
                dup 6
                {&quotient_segment_codeword_weights_from_be_weights}
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *fri_revealed *etrows *qseg_elems *quotient_segment_codeword_weights

                push {ood_curr_row_quot_segments_for_p_pointer_alloc.read_address()}
                read_mem {ood_curr_row_quot_segments_for_p_pointer_alloc.num_words()}
                pop 1
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *fri_revealed *etrows *qseg_elems *quotient_segment_codeword_weights *ood_curr_row_quot_segments_p

                call {inner_product_4_xfes}
                push -1 xb_mul // the weights are negated
                hint out_of_domain_curr_row_quotient_segment_value_for_p: XFieldElement = stack[0..3]
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *fri_revealed *etrows *qseg_elems [out_of_domain_curr_row_quotient_segment_value_for_p]

                push {ood_curr_row_quotient_segment_value_for_p_pointer_alloc.write_address()}
                write_mem {ood_curr_row_quotient_segment_value_for_p_pointer_alloc.num_words()}
                pop 1
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *fri_revealed *etrows *qseg_elems

                // The "r" value weighs the r-row with quotient-segment weights 1..=4
                dup 6
                {&quotient_segment_codeword_weights_from_be_weights}
                addi {R_WEIGHTS_OFFSET}
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *fri_revealed *etrows *qseg_elems *quotient_segment_codeword_weights[1]

                push {ood_curr_row_quot_segments_for_r_pointer_alloc.read_address()}
                read_mem {ood_curr_row_quot_segments_for_r_pointer_alloc.num_words()}
                pop 1
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *fri_revealed *etrows *qseg_elems *quotient_segment_codeword_weights[1] *ood_curr_row_quot_segments_r

                call {inner_product_4_xfes}
                push -1 xb_mul // the weights are negated
                hint out_of_domain_curr_row_quotient_segment_value_for_r: XFieldElement = stack[0..3]
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *fri_revealed *etrows *qseg_elems [out_of_domain_curr_row_quotient_segment_value_for_r]

                push {ood_curr_row_quotient_segment_value_for_r_pointer_alloc.write_address()}
                write_mem {ood_curr_row_quotient_segment_value_for_r_pointer_alloc.num_words()}
                pop 1
                // _ num_colli *beqd_ws *oodpnts *fri *btrows *fri_revealed *etrows *qseg_elems

                // Put fri domain generator and domain offset on stack
                swap 4
                dup 0
                {&domain_offset_field}
                read_mem 1
                pop 1
                hint fri_domain_offset = stack[0]
                // _ num_colli *beqd_ws *oodpnts *qseg_elems *btrows *fri_revealed *etrows *fri domain_offset

                swap 1
                {&domain_generator_field}
                read_mem 1
                pop 1
                hint fri_domain_gen = stack[0]
                // _ num_colli *beqd_ws *oodpnts *qseg_elems *btrows *fri_revealed *etrows domain_offset fri_gen

                // adjust relevant pointers to point to last word in sequence, as they are traversed
                // high-to-low in the main loop

                // Adjust *fri_revealed (list) to point to last word
                pick 3
                dup 8
                push {EXTENSION_DEGREE + 1} // size of element in `fri_revealed` list
                mul
                add
                hint fri_revealed_elem = stack[0]
                place 3

                // Adjust *btrows (list) to point to last element
                pick 4
                addi 1
                dup 8
                addi -1
                push {MasterMainTable::NUM_COLUMNS} // size of element of main row list
                mul
                add
                hint main_table_row = stack[0]
                place 4

                // Adjust *etrows (list) to point to last element
                pick 2
                addi 1
                dup 8
                addi -1
                push {MasterAuxTable::NUM_COLUMNS * EXTENSION_DEGREE} // size of element of aux row list
                mul
                add
                hint aux_table_row = stack[0]
                place 2

                // Adjust *qseg_elems to point to last element
                pick 5
                addi 1
                dup 8
                addi -1
                push {NUM_RANDOMIZED_QUOTIENT_SEGMENTS * EXTENSION_DEGREE} // size of element of quot row list
                mul
                add
                hint quotient_segment_elem = stack[0]
                place 5

                // _ num_colli *beqd_ws *oodpnts *qseg_elems *btrows *fri_revealed *etrows domain_offset fri_gen

                /* reorganize stack for main-loop */
                place 7
                place 6
                place 5
                place 4
                place 4
                place 3
                // _ num_colli fri_gen domain_offset *etrows_last_elem *btrows_last_elem *qseg_elems_last_elem *fri_revealed_last_elem *beqd_ws *oodpnts

                pick 6
                push -1
                mul
                place 6
                // _ num_colli fri_gen (-domain_offset) *etrows_last_elem *btrows_last_elem *qseg_elems_last_elem *fri_revealed_last_elem *beqd_ws *oodpnts

                pick 8
                push {-bfe!(MasterAuxTable::NUM_COLUMNS * EXTENSION_DEGREE)}
                mul
                dup 6
                add
                place 6
                // _ fri_gen domain_offset *etrow_end *etrows_last_elem *btrows_last_elem *qseg_elems_last_elem *fri_revealed_last_elem *beqd_ws *oodpnts

                {&before_main_loop}
                call {main_loop_label}
                // _ fri_gen domain_offset *etrow_end *etrow_end *btrows_elem *qseg_elem *fri_revealed_elem *beqd_ws *oodpnts
                {&after_main_loop}

                /* Cleanup stack */
                pop 5 pop 4

                return

                {&main_loop}
        )
    }
}

#[cfg(test)]
pub mod tests {
    use std::collections::HashMap;

    use num_traits::ConstZero;
    use triton_vm::obligation::Obligation;
    use triton_vm::obligation::ObligationWitness;
    use triton_vm::proof_item::ProofItem;

    use super::*;
    use crate::execute_test;
    use crate::maybe_write_debuggable_vm_state_to_disk;
    use crate::memory::FIRST_NON_DETERMINISTICALLY_INITIALIZED_MEMORY_ADDRESS;
    use crate::test_helpers::maybe_write_tvm_output_to_disk;
    use crate::test_helpers::verify_sponge_equivalence;
    use crate::test_prelude::*;
    use crate::verifier::claim::shared::insert_claim_into_static_memory;
    use crate::verifier::master_table::air_constraint_evaluation::an_integral_but_profane_dynamic_memory_layout;

    #[ignore = "Used for debugging when comparing two versions of the verifier"]
    #[macro_rules_attr::apply(test)]
    fn verify_from_stored_proof_output() {
        use std::fs::File;
        let stark = File::open("stark.json").expect("stark file should open read only");
        let stark: Stark = serde_json::from_reader(stark).unwrap();
        let claim = File::open("claim.json").expect("claim file should open read only");
        let claim_for_proof: Claim = serde_json::from_reader(claim).unwrap();
        let proof = File::open("proof.json").expect("proof file should open read only");
        let proof: Proof = serde_json::from_reader(proof).unwrap();

        let snippet = StarkVerify {
            stark,
            memory_layout: MemoryLayout::conventional_dynamic(),
            defer_air: false,
        };
        let mut nondeterminism = NonDeterminism::new(vec![]);
        snippet.update_nondeterminism(&mut nondeterminism, &proof, &claim_for_proof);
        let proof_hints_pointer =
            write_proof_and_hints(&snippet, &mut nondeterminism.ram, &proof, &claim_for_proof);

        let (claim_pointer, claim_size) =
            insert_claim_into_static_memory(&mut nondeterminism.ram, &claim_for_proof);

        let default_proof_pointer = BFieldElement::ZERO;

        let mut init_stack = [
            snippet.init_stack_for_isolated_run(),
            vec![claim_pointer, default_proof_pointer, proof_hints_pointer],
        ]
        .concat();
        let code = snippet.link_for_isolated_run_populated_static_memory(claim_size);
        let _final_tasm_state = execute_test(
            &code,
            &mut init_stack,
            snippet.stack_diff(),
            vec![],
            nondeterminism,
            None,
        );
    }

    fn vm_state_for_log2_padded_height_proof_element(log2_padded_height: u32) -> VMState {
        let mut proof_stream = ProofStream::new();
        proof_stream.enqueue(ProofItem::Log2PaddedHeight(log2_padded_height));
        let proof: Proof = proof_stream.into();

        let mut nondeterminism = NonDeterminism::new(vec![]);
        let proof_hints_pointer = encode_to_memory(
            &mut nondeterminism.ram,
            FIRST_NON_DETERMINISTICALLY_INITIALIZED_MEMORY_ADDRESS,
            &proof,
        );
        let (claim_pointer, claim_size) = insert_claim_into_static_memory(
            &mut nondeterminism.ram,
            &Claim::new(Digest::default()),
        );

        let snippet = StarkVerify {
            stark: Stark::default().with_ldt_choice(LdtChoice::Stir),
            memory_layout: MemoryLayout::conventional_static(),
            defer_air: false,
        };
        let init_stack = [
            snippet.init_stack_for_isolated_run(),
            vec![
                claim_pointer,
                FIRST_NON_DETERMINISTICALLY_INITIALIZED_MEMORY_ADDRESS,
                proof_hints_pointer,
            ],
        ]
        .concat();

        let program =
            Program::new(&snippet.link_for_isolated_run_populated_static_memory(claim_size));
        let mut vm_state = VMState::new(program, [].into(), nondeterminism.clone());
        vm_state.op_stack.stack = init_stack.clone();

        vm_state
    }

    #[macro_rules_attr::apply(test)]
    fn fail_on_too_big_log2_padded_height() {
        for too_big_padded_height in [32, 33, 40, 41, 999] {
            let mut vm_state = vm_state_for_log2_padded_height_proof_element(too_big_padded_height);
            let error = vm_state.run().unwrap_err();
            match error {
                InstructionError::AssertionFailed(assertion_error) => {
                    assert_eq!(
                        StarkVerify::LOG2_PADDED_HEIGHT_TOO_LARGE,
                        assertion_error.id.unwrap()
                    );
                }
                _ => panic!(),
            }
        }
    }

    #[macro_rules_attr::apply(test)]
    fn fail_on_too_small_log2_padded_height() {
        for too_small_padded_height in 0..8 {
            let mut vm_state =
                vm_state_for_log2_padded_height_proof_element(too_small_padded_height);
            let error = vm_state.run().unwrap_err();
            match error {
                InstructionError::AssertionFailed(assertion_error) => {
                    assert_eq!(
                        StarkVerify::LOG2_PADDED_HEIGHT_TOO_SMALL,
                        assertion_error.id.unwrap()
                    );
                }
                _ => panic!(),
            }
        }
    }

    /// Run the verifier, and return the cycle count and inner padded
    /// height for crude benchmarking.
    /// Verifies an honest proof with all memory the verifier allocates filled
    /// with random values beforehand: static memory, the challenges, and the
    /// first words of the first dynamically allocated pages. Memory is
    /// nondeterministically initialized, so a word read before it is written
    /// holds whatever the prover chose; with random values there, verification
    /// fails. Words the test places itself (proof, claim, hints) stay as they
    /// are, and so does the state of `dyn_malloc`, which is read before it is
    /// written by design.
    #[macro_rules_attr::apply(test)]
    fn verify_with_poisoned_memory() {
        let mut rng = StdRng::seed_from_u64(0x9015_0bed);
        for layout in [
            MemoryLayout::conventional_static(),
            MemoryLayout::conventional_dynamic(),
        ] {
            let stark = Stark::default().with_ldt_choice(LdtChoice::Stir);
            let (mut non_determinism, claim, proof_hints_pointer) =
                prove_and_get_non_determinism_and_claim(
                    factorial_program_with_io(),
                    &[3_u32.into()],
                    NonDeterminism::default(),
                    &stark,
                );
            let (claim_pointer, claim_size) =
                insert_claim_into_static_memory(&mut non_determinism.ram, &claim);
            let snippet = StarkVerify {
                stark,
                memory_layout: layout,
                defer_air: false,
            };

            let mut library = Library::with_preallocated_memory(claim_size);
            library.import(Box::new(snippet));
            let static_words = (0..library.num_allocated_words())
                .map(|i| crate::library::STATIC_MEMORY_FIRST_ADDRESS - bfe!(i));
            let challenge_words =
                (0..3 * Challenges::COUNT as u64).map(|i| layout.challenges_pointer() + bfe!(i));
            let dynamic_words =
                (1..=16_u64).flat_map(|page| (0..1 << 12).map(move |i| bfe!(page * (1 << 32) + i)));
            for address in static_words.chain(challenge_words).chain(dynamic_words) {
                non_determinism
                    .ram
                    .entry(address)
                    .or_insert_with(|| rng.random());
            }

            let mut init_stack = [
                snippet.init_stack_for_isolated_run(),
                vec![claim_pointer, bfe!(0), proof_hints_pointer],
            ]
            .concat();
            let code = snippet.link_for_isolated_run_populated_static_memory(claim_size);
            execute_test(
                &code,
                &mut init_stack,
                snippet.stack_diff(),
                vec![],
                non_determinism,
                None,
            )
            .unwrap();
        }
    }

    fn test_verify_and_report_basic_features(
        inner_nondeterminism: NonDeterminism,
        inner_program: Program,
        inner_public_input: &[BFieldElement],
        stark: Stark,
        layout: MemoryLayout,
    ) -> (usize, usize) {
        let (mut non_determinism, claim_for_proof, proof_hints_pointer) =
            prove_and_get_non_determinism_and_claim(
                inner_program.clone(),
                inner_public_input,
                inner_nondeterminism.clone(),
                &stark,
            );

        let (claim_pointer, claim_size) =
            insert_claim_into_static_memory(&mut non_determinism.ram, &claim_for_proof);

        let default_proof_pointer = bfe!(0);

        let snippet = StarkVerify {
            stark,
            memory_layout: layout,
            defer_air: false,
        };
        let mut init_stack = [
            snippet.init_stack_for_isolated_run(),
            vec![claim_pointer, default_proof_pointer, proof_hints_pointer],
        ]
        .concat();
        let code = snippet.link_for_isolated_run_populated_static_memory(claim_size);

        let program = Program::new(&code);
        let mut vm_state = VMState::new(program, [].into(), non_determinism.clone());
        vm_state.op_stack.stack = init_stack.clone();
        maybe_write_debuggable_vm_state_to_disk(&vm_state);

        let final_tasm_state = execute_test(
            &code,
            &mut init_stack,
            snippet.stack_diff(),
            vec![],
            non_determinism.clone(),
            None,
        )
        .unwrap();

        // The two verifiers absorb the same values in the same order and
        // squeeze the same challenges, so their transcripts end in the same
        // sponge state. The tasm verifier's transcript ends where the STIR
        // verifier absorbs its proof hints.
        let proof = *Proof::decode_from_memory(
            &non_determinism.ram,
            FIRST_NON_DETERMINISTICALLY_INITIALIZED_MEMORY_ADDRESS,
        )
        .unwrap();
        let (_, _, rust_sponge, _) =
            snippet.replay_rust_verifier_transcript(&proof, &claim_for_proof);
        let tasm_sponge = sponge_at_end_of_transcript(vm_state, &snippet.stark);
        verify_sponge_equivalence(&Some(rust_sponge), &Some(tasm_sponge));

        let (aet, _public_output) = VM::trace_execution(
            inner_program,
            (&claim_for_proof.input).into(),
            inner_nondeterminism,
        )
        .unwrap();
        let inner_padded_height = aet.padded_height();

        (final_tasm_state.cycle_count as usize, inner_padded_height)
    }

    /// Run the VM up to the point where the STIR verifier starts absorbing its
    /// proof hints, after the last challenge, and return the sponge state
    /// there.
    fn sponge_at_end_of_transcript(mut vm_state: VMState, stark: &Stark) -> Tip5 {
        let label = format!("{}_finish", stir::stir_verify_for(stark).entrypoint());
        while vm_state
            .program
            .label_for_address(vm_state.instruction_pointer as u64)
            != label
        {
            vm_state.step().unwrap();
        }
        vm_state.sponge.unwrap()
    }

    #[macro_rules_attr::apply(test)]
    fn different_fri_expansion_factors() {
        const FACTORIAL_ARGUMENT: u32 = 3;

        for log2_of_fri_expansion_factor in 2..=5 {
            println!("log2_of_fri_expansion_factor: {log2_of_fri_expansion_factor}");
            let factorial_program = factorial_program_with_io();
            let stark =
                Stark::new(160, log2_of_fri_expansion_factor).with_ldt_choice(LdtChoice::Stir);
            let (cycle_count, inner_padded_height) = test_verify_and_report_basic_features(
                NonDeterminism::default(),
                factorial_program,
                &[FACTORIAL_ARGUMENT.into()],
                stark,
                MemoryLayout::conventional_static(),
            );
            println!(
                "TASM-verifier of factorial({FACTORIAL_ARGUMENT}):\n
                Fri expansion factor: {}\n
                clock cycle count: {}.\n
                Inner padded height was: {}",
                1 << log2_of_fri_expansion_factor,
                cycle_count,
                inner_padded_height,
            );
        }
    }

    /// Run the tasm verifier on `(claim, proof)`, with the nondeterminism that
    /// [`StarkVerify::update_nondeterminism`] supplies for `(honest_claim,
    /// proof)`.
    fn run_tasm_verifier(
        stark: Stark,
        claim: &Claim,
        honest_claim: &Claim,
        proof: &Proof,
    ) -> Result<VMState, RustShadowError> {
        let snippet = StarkVerify::new_with_static_layout(stark);
        let mut non_determinism = NonDeterminism::default();
        snippet.update_nondeterminism(&mut non_determinism, proof, honest_claim);
        let proof_hints_pointer =
            write_proof_and_hints(&snippet, &mut non_determinism.ram, proof, honest_claim);
        let (claim_pointer, claim_size) =
            insert_claim_into_static_memory(&mut non_determinism.ram, claim);
        let mut stack = [
            snippet.init_stack_for_isolated_run(),
            vec![claim_pointer, bfe!(0), proof_hints_pointer],
        ]
        .concat();
        let code = snippet.link_for_isolated_run_populated_static_memory(claim_size);
        execute_test(
            &code,
            &mut stack,
            snippet.stack_diff(),
            vec![],
            non_determinism,
            None,
        )
    }

    /// Run the verifier that defers the AIR on `proof`, with the record at
    /// `record`, and return the inputs of the AIR relation that it leaves in
    /// memory, in the order of `AirInputs::inputs`, and the memory.
    pub(crate) fn run_deferring_verifier(
        stark: Stark,
        claim: &Claim,
        proof: &Proof,
    ) -> Result<(Vec<XFieldElement>, HashMap<BFieldElement, BFieldElement>), RustShadowError> {
        use crate::verifier::plonk::air_inputs::*;

        let record = bfe!(DEFERRING_RECORD);
        let snippet = StarkVerify::new_with_static_layout(stark).deferring_air();
        let mut non_determinism = NonDeterminism::default();
        snippet.update_nondeterminism(&mut non_determinism, proof, claim);
        let proof_hints_pointer =
            write_proof_and_hints(&snippet, &mut non_determinism.ram, proof, claim);
        let (claim_pointer, claim_size) =
            insert_claim_into_static_memory(&mut non_determinism.ram, claim);
        let mut stack = [
            snippet.init_stack_for_isolated_run(),
            vec![claim_pointer, bfe!(0), proof_hints_pointer, record],
        ]
        .concat();
        let code = snippet.link_for_isolated_run_populated_static_memory(claim_size);
        let vm_state = execute_test(
            &code,
            &mut stack,
            snippet.stack_diff(),
            vec![],
            non_determinism,
            None,
        )?;
        let word = |address: BFieldElement| vm_state.ram.get(&address).copied().unwrap_or_default();
        let xfes = |start: BFieldElement, len: usize| {
            (0..len)
                .map(|i| {
                    let a = start + bfe!(3 * i as u64);
                    XFieldElement::new([word(a), word(a + bfe!(1)), word(a + bfe!(2))])
                })
                .collect::<Vec<_>>()
        };
        let pointer = |i: usize| word(record + bfe!((record::ROW_POINTERS + i) as u64));
        let inputs = [
            xfes(pointer(3), NUM_MAIN),
            xfes(pointer(2), NUM_AUX),
            xfes(pointer(1), NUM_MAIN),
            xfes(pointer(0), NUM_AUX),
            xfes(record + bfe!(record::TAIL as u64), NUM_TAIL),
        ]
        .concat();
        Ok((inputs, vm_state.ram))
    }

    /// Prints the profile of the verifier that defers the AIR on a proof of
    /// direct obligations with exponent `CORRECTION + 1`, default 3.
    #[ignore = "prints a profile; for performance work"]
    #[macro_rules_attr::apply(test)]
    fn profile_deferring_verifier() {
        let stark = Stark::default();
        let c = std::env::var("CORRECTION").map_or(2, |v| v.parse().unwrap());
        let (claim, proof) = proof_with_direct_obligations(stark, c);
        let record = bfe!(DEFERRING_RECORD);
        let snippet = StarkVerify::new_with_static_layout(stark).deferring_air();
        let mut non_determinism = NonDeterminism::default();
        snippet.update_nondeterminism(&mut non_determinism, &proof, &claim);
        let proof_hints_pointer =
            write_proof_and_hints(&snippet, &mut non_determinism.ram, &proof, &claim);
        let (claim_pointer, claim_size) =
            insert_claim_into_static_memory(&mut non_determinism.ram, &claim);
        let stack = [
            snippet.init_stack_for_isolated_run(),
            vec![claim_pointer, bfe!(0), proof_hints_pointer, record],
        ]
        .concat();
        let code = snippet.link_for_isolated_run_populated_static_memory(claim_size);
        let program =
            crate::test_helpers::prepend_program_with_stack_setup(&stack, &Program::new(&code));
        let profile = crate::generate_full_profile(
            &snippet.entrypoint(),
            program,
            &PublicInput::default(),
            &non_determinism,
        );
        println!("{profile}");
    }

    /// The address of the record of [`run_deferring_verifier`].
    pub(crate) const DEFERRING_RECORD: u64 = 1 << 40;

    #[macro_rules_attr::apply(test)]
    fn deferred_checks_hold_in_the_circuit() {
        use crate::verifier::plonk::deferred::Shape;
        use crate::verifier::plonk::deferred::read_cells;
        use crate::verifier::plonk::prover::Circuit;

        let stark = Stark::default();
        let program = triton_program!(read_io 1 push 2 mul write_io 1 halt);
        let input = PublicInput::new(bfe_vec![21]);
        let (_, claim, proof) =
            triton_vm::prove_program(program, input, NonDeterminism::default()).unwrap();
        let with_terms = (0..3).map(|c| proof_with_direct_obligations(stark, c));
        for (claim, proof) in [(claim, proof)].into_iter().chain(with_terms) {
            let (air, ram) = run_deferring_verifier(stark, &claim, &proof).unwrap();
            let word = |a: BFieldElement| ram.get(&a).copied().unwrap_or_default();
            let (key, cells) = read_cells(&stark, word, bfe!(DEFERRING_RECORD));
            let shape = Shape::new(&stark, key);
            let inputs = [air, vec![xfe!(0)], cells].concat();
            let circuit = Circuit::with_shape(16, inputs.len().div_ceil(3), &shape);
            assert_eq!(Vec::<usize>::new(), circuit.failing_gates(&inputs));

            // Every scalar is checked but γ, at which the honest cells satisfy
            // the identities of STIR for every value, and the slots of the
            // term that the shape does not use. The verifier writes them all.
            use crate::verifier::plonk::deferred::scalar;
            let base = crate::verifier::plonk::air_inputs::NUM_CIRCUIT_INPUTS;
            let changed_fails = |cell: usize| {
                let mut wrong = inputs.clone();
                wrong[cell] += bfe!(1);
                !circuit.failing_gates(&wrong).is_empty()
            };
            let free_scalars = (0..shape.num_scalars())
                .filter(|&i| !changed_fails(base + i))
                .collect_vec();
            let (groups, psi_used) = match key.term {
                None => (0, false),
                Some(term) => (term.groups, term.e > 1),
            };
            let expected = [scalar::GAMMA]
                .into_iter()
                .chain((!psi_used).then_some(scalar::PSI_TERM))
                .chain((groups..scalar::MAX_GROUPS).map(|g| scalar::MINUS_POINTS + g))
                .collect_vec();
            assert_eq!(expected, free_scalars);

            // so is the first cell of every other region, after the header of
            // the leaves
            let mut start = base;
            for (i, (kind, num_cells)) in shape.regions().into_iter().enumerate() {
                let header = match (i, kind) {
                    (0, _) => None,
                    (_, crate::verifier::plonk::deferred::Kind::Word)
                        if num_cells % (2 + 3 * shape.k) == 0 =>
                    {
                        Some(crate::verifier::plonk::deferred::LEAF_HEADER)
                    }
                    _ => Some(0),
                };
                if let Some(h) = header {
                    assert!(changed_fails(start + h), "region {i}");
                }
                start += num_cells;
            }

            // a changed cell of a leaf fails some gate
            let mut wrong = inputs.clone();
            let leaf_cell = crate::verifier::plonk::air_inputs::NUM_CIRCUIT_INPUTS
                + shape.num_scalars()
                + crate::verifier::plonk::deferred::LEAF_HEADER;
            wrong[leaf_cell] += bfe!(1);
            assert!(!circuit.failing_gates(&wrong).is_empty());
        }
    }

    /// The AIR relation for the input of `AirInputs`, evaluated with the Rust
    /// evaluation of the constraints: `Σ_i α^i C_i Z⁻¹_type(i) - Q`.
    fn air_relation_residue(
        inputs: &crate::verifier::plonk::air_inputs::AirInputs,
    ) -> XFieldElement {
        use ndarray::Array1;
        use triton_vm::challenges::Challenges;
        use triton_vm::table::auxiliary_table::Evaluable;
        let row = |r: &[XFieldElement]| Array1::from(r.to_vec());
        let (cm, ca, nm, na) = (
            row(&inputs.curr_main),
            row(&inputs.curr_aux),
            row(&inputs.next_main),
            row(&inputs.next_aux),
        );
        let challenges = Challenges {
            challenges: inputs.challenges.clone().try_into().unwrap(),
        };
        let types = [
            MasterAuxTable::evaluate_initial_constraints(cm.view(), ca.view(), &challenges),
            MasterAuxTable::evaluate_consistency_constraints(cm.view(), ca.view(), &challenges),
            MasterAuxTable::evaluate_transition_constraints(
                cm.view(),
                ca.view(),
                nm.view(),
                na.view(),
                &challenges,
            ),
            MasterAuxTable::evaluate_terminal_constraints(cm.view(), ca.view(), &challenges),
        ];
        let summands = types
            .iter()
            .zip(inputs.zerofier_inverses)
            .flat_map(|(cs, z)| cs.iter().map(move |&c| c * z));
        let mut power = xfe!(1);
        let mut sum = xfe!(0);
        for s in summands {
            sum += power * s;
            power *= inputs.alpha;
        }
        sum - inputs.quotient_value
    }

    #[macro_rules_attr::apply(test)]
    fn deferring_verifier_records_the_inputs_of_the_air_relation() {
        use crate::verifier::plonk::air_inputs::AirInputs;

        let stark = Stark::default();
        let program = triton_program!(read_io 1 push 2 mul write_io 1 halt);
        let input = PublicInput::new(bfe_vec![21]);
        let (_, claim, proof) =
            triton_vm::prove_program(program, input, NonDeterminism::default()).unwrap();
        let (with_obligations_claim, with_obligations_proof) =
            proof_with_direct_obligations(stark, 1);

        // the term of these obligations has no form that the circuit checks
        let (slow_claim, slow_proof) = proof_with_obligations(stark);
        assert!(run_deferring_verifier(stark, &slow_claim, &slow_proof).is_err());

        for (claim, proof) in [
            (claim, proof),
            (with_obligations_claim, with_obligations_proof),
        ] {
            let expected = AirInputs::of(&stark, &claim, &proof).unwrap();
            assert_eq!(xfe!(0), air_relation_residue(&expected));
            let (inputs, _) = run_deferring_verifier(stark, &claim, &proof).unwrap();
            let mismatches = expected
                .inputs()
                .iter()
                .zip(&inputs)
                .enumerate()
                .filter(|(_, (a, b))| a != b)
                .map(|(i, _)| i)
                .collect::<Vec<_>>();
            assert!(
                mismatches.is_empty(),
                "mismatches at {:?}",
                &mismatches[..mismatches.len().min(20)]
            );
        }
    }

    /// A proof of a program that writes one direct obligation of width 2 and
    /// two obligations of widths 3 and 1 on a subgroup of length 2^12, which
    /// get rounds.
    fn proof_with_obligations(stark: Stark) -> (Claim, Proof) {
        let (program, input, witnesses, obligations) = program_with_obligations(stark);
        let non_determinism = NonDeterminism::default().with_obligations(witnesses);
        let (_, claim, proof) = triton_vm::prove_program(program, input, non_determinism).unwrap();
        assert_eq!(obligations, claim.obligations);
        (claim, proof)
    }

    /// The program of [`proof_with_obligations`], its input, the witnesses of
    /// its obligations, and the obligations.
    fn program_with_obligations(
        stark: Stark,
    ) -> (
        Program,
        PublicInput,
        Vec<ObligationWitness>,
        Vec<Obligation>,
    ) {
        let mut rng = StdRng::seed_from_u64(0x0b1);
        let mut witness =
            |offset, log2_len, degree_bound: usize, width, num_points| ObligationWitness {
                coefficients: (0..width)
                    .map(|_| (0..degree_bound).map(|_| rng.random()).collect())
                    .collect(),
                domain_offset: offset,
                log2_domain_length: log2_len,
                points: (0..num_points).map(|_| rng.random()).collect(),
            };
        let copy_input = |len| {
            let code = "read_io 1 write_pcs 1 ".repeat(len) + "halt";
            Program::from_code(&code).unwrap()
        };

        // the shape of the stream, and with it the padded height, does not
        // depend on the values
        let mut witnesses = vec![
            witness(bfe!(1), 0, 0, 2, 2),
            // inside D until relabeling moves it
            witness(BFieldElement::generator(), 12, 1 << 9, 3, 4),
            witness(bfe!(1), 12, 300, 1, 1),
        ];
        let dummies = witnesses
            .iter()
            .map(|w| Obligation {
                root: Digest::default(),
                domain_offset: w.domain_offset,
                log2_domain_length: w.log2_domain_length,
                degree_bound: 0,
                width: w.coefficients.len() as u32,
                points: w.points.clone(),
                values: vec![xfe!(0); w.coefficients.len() * w.points.len()],
            })
            .collect_vec();
        let stream_len = Obligation::stream(&dummies).len();
        let program = copy_input(stream_len);
        let input = PublicInput::new(vec![bfe!(0); stream_len]);
        let (aet, _) = VM::trace_execution(program.clone(), input, [].into()).unwrap();
        let ldt = stark.ldt(aet.padded_height()).unwrap();
        let domain = ldt.initial_domain();
        let ldt_degree_bound = stark.ldt_degree_bound(&*ldt);
        // another offset than that of D: relabeling puts it on D
        witnesses[0] = witness(bfe!(3), domain.len().ilog2(), ldt_degree_bound, 2, 2);

        let degree_bounds = [ldt_degree_bound, 1 << 9, 300];
        let obligations = witnesses
            .iter()
            .zip(degree_bounds)
            .map(|(w, d)| w.obligation(d as u32).unwrap())
            .collect_vec();
        let input = PublicInput::new(Obligation::stream(&obligations));
        (program, input, witnesses, obligations)
    }

    /// Direct obligations of widths 1 to 11, whose rows have every length
    /// modulo the rate of Tip5, so that every leaf loop of the openings runs:
    /// the loops by width up to 10, and the loops by remainder for width 11.
    /// The columns of even width have two points, the others one, and all
    /// columns share their first point, so that the tasm verifier groups equal
    /// points. Each obligation declares the degree bound d + m, so that every
    /// degree correction is the identity. A changed opened value and a changed
    /// value of an obligation make both verifiers reject.
    #[macro_rules_attr::apply(test)]
    fn direct_obligations_of_every_row_length_modulo_the_rate() {
        direct_obligations_of_every_row_length(0);
    }

    /// As [`direct_obligations_of_every_row_length_modulo_the_rate`], with the
    /// degree bound d + m - 1, so that every degree correction has the
    /// exponent 2, and the tasm verifier sums by point with the factor G.
    #[macro_rules_attr::apply(test)]
    fn direct_obligations_with_one_correction_term() {
        direct_obligations_of_every_row_length(1);
    }

    /// As [`direct_obligations_of_every_row_length_modulo_the_rate`], with the
    /// degree bound d + m - 2, so that every degree correction has the
    /// exponent 3.
    #[macro_rules_attr::apply(test)]
    fn direct_obligations_with_two_correction_terms() {
        direct_obligations_of_every_row_length(2);
    }

    /// A proof of 11 direct obligations of widths 1 to 11, see
    /// [`direct_obligations_of_every_row_length_modulo_the_rate`].
    pub(crate) fn proof_with_direct_obligations(
        stark: Stark,
        correction_terms: usize,
    ) -> (Claim, Proof) {
        let mut rng = StdRng::seed_from_u64(0x0b2);
        let widths = 1..=11_u32;
        let (zeta, eta) = (rng.random::<XFieldElement>(), rng.random());
        let points = widths
            .clone()
            .map(|w| {
                if w % 2 == 0 {
                    vec![zeta, eta]
                } else {
                    vec![zeta]
                }
            })
            .collect_vec();
        let dummies = widths
            .clone()
            .zip(&points)
            .map(|(width, points)| Obligation {
                root: Digest::default(),
                domain_offset: bfe!(7),
                log2_domain_length: 0,
                degree_bound: 0,
                width,
                points: points.clone(),
                values: vec![xfe!(0); width as usize * points.len()],
            })
            .collect_vec();
        let stream_len = Obligation::stream(&dummies).len();
        let program =
            Program::from_code(&("read_io 1 write_pcs 1 ".repeat(stream_len) + "halt")).unwrap();
        let (aet, _) = VM::trace_execution(
            program.clone(),
            PublicInput::new(vec![bfe!(0); stream_len]),
            [].into(),
        )
        .unwrap();
        let ldt = stark.ldt(aet.padded_height()).unwrap();
        let log2_d = ldt.initial_domain().len().ilog2();
        let d = stark.ldt_degree_bound(&*ldt);
        let witnesses = widths
            .zip(points)
            .map(|(width, points)| ObligationWitness {
                coefficients: (0..width)
                    .map(|_| (0..d - correction_terms).map(|_| rng.random()).collect())
                    .collect(),
                domain_offset: bfe!(7),
                log2_domain_length: log2_d,
                points,
            })
            .collect_vec();
        let obligations = witnesses
            .iter()
            .map(|w| {
                let bound = d + w.points.len() - correction_terms;
                w.obligation(bound as u32).unwrap()
            })
            .collect_vec();
        let input = PublicInput::new(Obligation::stream(&obligations));
        let non_determinism = NonDeterminism::default().with_obligations(witnesses);
        let (_, claim, proof) = triton_vm::prove_program(program, input, non_determinism).unwrap();
        (claim, proof)
    }

    /// The degree bound of each obligation is d + m - `correction_terms`.
    fn direct_obligations_of_every_row_length(correction_terms: usize) {
        let stark = Stark::default();
        let (claim, proof) = proof_with_direct_obligations(stark, correction_terms);
        stark.verify(&claim, &proof).unwrap();
        run_tasm_verifier(stark, &claim, &claim, &proof).unwrap();
        let mut proof_stream = ProofStream::try_from(&proof).unwrap();
        let item = proof_stream
            .items
            .iter_mut()
            .find_map(|item| match item {
                ProofItem::ObligationValues(values) => Some(values),
                _ => None,
            })
            .unwrap();
        item[0] += xfe!(1);
        let bad_proof = Proof::from(&proof_stream);
        assert!(stark.verify(&claim, &bad_proof).is_err());

        // The tasm verifier reads the opened rows from secret input, the
        // last 10 words of which the last absorption only divines: change
        // the last word of the last opened row's leaf.
        let snippet = StarkVerify::new_with_static_layout(stark);
        let mut non_determinism = NonDeterminism::default();
        snippet.update_nondeterminism(&mut non_determinism, &proof, &claim);
        let len = non_determinism.individual_tokens.len();
        non_determinism.individual_tokens[len - tip5::RATE - 1] += bfe!(1);
        let proof_hints_pointer =
            write_proof_and_hints(&snippet, &mut non_determinism.ram, &proof, &claim);
        let (claim_pointer, claim_size) =
            insert_claim_into_static_memory(&mut non_determinism.ram, &claim);
        let stack = [
            snippet.init_stack_for_isolated_run(),
            vec![claim_pointer, bfe!(0), proof_hints_pointer],
        ]
        .concat();
        let code = snippet.link_for_isolated_run_populated_static_memory(claim_size);
        let program =
            crate::test_helpers::prepend_program_with_stack_setup(&stack, &Program::new(&code));
        let error = VM::run(program, PublicInput::default(), non_determinism).unwrap_err();
        let InstructionError::VectorAssertionFailed(_, assertion) = error.source else {
            panic!("expected a failed vector assertion, got {error}");
        };
        assert_eq!(
            Some(ObligationRounds::WRONG_ROOT),
            assertion.id,
            "the leaf check rejects"
        );

        let mut wrong_claim = claim.clone();
        wrong_claim.obligations[3].values[5] += xfe!(1);
        assert!(stark.verify(&wrong_claim, &proof).is_err());
        assert!(run_tasm_verifier(stark, &wrong_claim, &claim, &proof).is_err());
    }

    /// Exploration (PLONK for the AIR evaluation): profile of the tasm
    /// verifier on a proof with four direct obligations of the shapes of a
    /// PLONK proof (widths 3k, 2, 1, 9 with 1, 2, 1, 1 points, all at ζ and the
    /// second at ζω, for k copies of
    /// the circuit side by side, k from the environment variable `COPIES`,
    /// default 1), and on the same execution without obligations. With the
    /// environment variable `TREES=3`, the quotients go into the tuple of
    /// `(z, s)`: widths 3k, 8, 9 with 1, 2, 1 points.
    #[ignore = "exploration; prints two profiles"]
    #[macro_rules_attr::apply(test)]
    fn profile_plonk_shaped_direct_obligations() {
        let stark = Stark::default();
        let mut rng = StdRng::seed_from_u64(0x91);
        let copies: u32 = std::env::var("COPIES").map_or(1, |k| k.parse().unwrap());
        let shapes = match std::env::var("TREES").as_deref() {
            Ok("3") => vec![(3 * copies, 1), (8, 2), (9, 1)],
            _ => vec![(3 * copies, 1), (2, 2), (1, 1), (9, 1)],
        };
        // as in PLONK: every tuple at ζ, and (z, s) also at ζω
        let zeta_points: [XFieldElement; 2] = [rng.random(), rng.random()];
        let points = shapes
            .iter()
            .map(|&(_, m)| zeta_points[..m].to_vec())
            .collect_vec();
        let dummies = shapes
            .iter()
            .zip(&points)
            .map(|(&(width, _), points)| Obligation {
                root: Digest::default(),
                domain_offset: bfe!(7),
                log2_domain_length: 0,
                degree_bound: 0,
                width,
                points: points.clone(),
                values: vec![xfe!(0); width as usize * points.len()],
            })
            .collect_vec();
        let stream_len = Obligation::stream(&dummies).len();
        let code = "read_io 1 write_pcs 1 ".repeat(stream_len) + "halt";
        let (aet, _) = VM::trace_execution(
            Program::from_code(&code).unwrap(),
            PublicInput::new(vec![bfe!(0); stream_len]),
            [].into(),
        )
        .unwrap();
        let ldt = stark.ldt(aet.padded_height()).unwrap();
        let log2_d = ldt.initial_domain().len().ilog2();
        let d = stark.ldt_degree_bound(&*ldt);
        // SHRINK=k: the witnesses lie on a domain 2^k times shorter than D,
        // with degree bound a quarter of its length, so that each obligation
        // gets a round
        let shrink: u32 = std::env::var("SHRINK").map_or(0, |k| k.parse().unwrap());
        let log2_l = log2_d - shrink;
        let num_coefficients = if shrink > 0 {
            (1 << (log2_l - 2)) - 2
        } else {
            d - 1
        };
        let witnesses = shapes
            .iter()
            .zip(points)
            .map(|(&(width, _), points)| ObligationWitness {
                coefficients: (0..width)
                    .map(|_| (0..num_coefficients).map(|_| rng.random()).collect())
                    .collect(),
                domain_offset: bfe!(7),
                log2_domain_length: log2_l,
                points,
            })
            .collect_vec();
        let obligations = witnesses
            .iter()
            .map(|w| {
                // DEGREE_PLUS_M: declare d_y + m, so that the degree
                // correction is the identity; PLONK_BOUNDS: declare
                // d_y + m - 2, the degree bounds of `PlonkChecks`
                let m = w.points.len();
                let bound = if shrink > 0 {
                    num_coefficients + 2
                } else if std::env::var("DEGREE_PLUS_M").is_ok() {
                    d + m
                } else if std::env::var("PLONK_BOUNDS").is_ok() {
                    d + m - 2
                } else {
                    d
                };
                w.obligation(bound as u32).unwrap()
            })
            .collect_vec();
        let stream = Obligation::stream(&obligations);
        for (name, instr, nd) in [
            ("without", "write_io 1 ", NonDeterminism::default()),
            (
                "with",
                "write_pcs 1 ",
                NonDeterminism::default().with_obligations(witnesses.clone()),
            ),
        ] {
            let code = ("read_io 1 ".to_string() + instr).repeat(stream.len()) + "halt";
            let program = Program::from_code(&code).unwrap();
            let (mut non_determinism, claim, proof_hints_pointer) =
                prove_and_get_non_determinism_and_claim(program, &stream, nd, &stark);
            let claim_pointer = BFieldElement::new(1 << 30);
            encode_to_memory(&mut non_determinism.ram, claim_pointer, &claim);
            let snippet = StarkVerify {
                stark,
                memory_layout: MemoryLayout::conventional_static(),
                defer_air: false,
            };
            let init_stack = [
                snippet.init_stack_for_isolated_run(),
                vec![claim_pointer, BFieldElement::ZERO, proof_hints_pointer],
            ]
            .concat();
            let program = crate::test_helpers::prepend_program_with_stack_setup(
                &init_stack,
                &Program::new(&snippet.link_for_isolated_run()),
            );
            let profile = crate::generate_full_profile(
                name,
                program,
                &PublicInput::new(claim.input.clone()),
                &non_determinism,
            );
            println!(
                "log2 |D| = {log2_d}, proof size {}\n{profile}",
                non_determinism.ram.len()
            );
        }
    }

    #[macro_rules_attr::apply(test)]
    fn transcript_with_obligations_ends_in_the_rust_verifiers_sponge_state() {
        let stark = Stark::default();
        let (program, input, witnesses, _) = program_with_obligations(stark);
        let non_determinism = NonDeterminism::default().with_obligations(witnesses);
        test_verify_and_report_basic_features(
            non_determinism,
            program,
            &input.individual_tokens,
            stark,
            MemoryLayout::conventional_static(),
        );
    }

    #[macro_rules_attr::apply(test)]
    fn verify_proof_with_obligations_with_and_without_a_round() {
        let stark = Stark::default();
        let (claim, proof) = proof_with_obligations(stark);
        stark.verify(&claim, &proof).unwrap();
        run_tasm_verifier(stark, &claim, &claim, &proof).unwrap();

        // a wrong value of an obligation without and of two with a round
        for (j, i) in [(0, 3), (1, 7), (2, 0)] {
            let mut wrong_claim = claim.clone();
            wrong_claim.obligations[j].values[i] += xfe!(1);
            assert!(stark.verify(&wrong_claim, &proof).is_err());
            assert!(run_tasm_verifier(stark, &wrong_claim, &claim, &proof).is_err());
        }
    }

    #[macro_rules_attr::apply(test)]
    fn verify_shortest_possible_execution() {
        let stark = Stark::default().with_ldt_choice(LdtChoice::Stir);

        for memory_layout in [
            MemoryLayout::conventional_static(),
            MemoryLayout::conventional_dynamic(),
        ] {
            let program = triton_program!(halt);
            let (_, inner_padded_height) = test_verify_and_report_basic_features(
                NonDeterminism::default(),
                program,
                &[],
                stark,
                memory_layout,
            );
            assert_eq!(
                256, inner_padded_height,
                "This version of Triton VM has minimum padded height of 256"
            )
        }
    }

    fn verify_tvm_proof_factorial_program_basic_properties(mem_layout: MemoryLayout) {
        const FACTORIAL_ARGUMENT: u32 = 3;

        let factorial_program = factorial_program_with_io();
        let stark = Stark::default().with_ldt_choice(LdtChoice::Stir);
        let (cycle_count, inner_padded_height) = test_verify_and_report_basic_features(
            NonDeterminism::default(),
            factorial_program,
            &[FACTORIAL_ARGUMENT.into()],
            stark,
            mem_layout,
        );

        println!(
            "TASM-verifier of factorial({FACTORIAL_ARGUMENT}):\n
            clock cycle count: {cycle_count}.\n
            Inner padded height was: {inner_padded_height}",
        );
    }

    #[macro_rules_attr::apply(test)]
    fn verify_tvm_proof_factorial_program_conventional_static_memlayout() {
        verify_tvm_proof_factorial_program_basic_properties(MemoryLayout::conventional_static());
    }

    #[macro_rules_attr::apply(test)]
    fn verify_tvm_proof_factorial_program_conventional_dynamic_memlayout() {
        verify_tvm_proof_factorial_program_basic_properties(MemoryLayout::conventional_dynamic());
    }

    #[macro_rules_attr::apply(test)]
    fn verify_tvm_proof_factorial_program_profane_dynamic_memlayout() {
        verify_tvm_proof_factorial_program_basic_properties(MemoryLayout::Dynamic(
            an_integral_but_profane_dynamic_memory_layout(),
        ));
    }

    pub(super) fn factorial_program_with_io() -> Program {
        triton_program!(
            read_io 1
            push 1               // n accumulator
            call factorial       // 0 accumulator!
            write_io 1
            halt

            factorial:           // n acc
                // if n == 0: return
                dup 1            // n acc n
                push 0 eq        // n acc n==0
                skiz             // n acc
                return           // 0 acc
                // else: multiply accumulator with n and recurse
                dup 1            // n acc n
                mul              // n acc·n
                pick 1           // acc·n n
                addi -1          // acc·n n-1
                place 1          // n-1 acc·n

                recurse
        )
    }

    /// Return data needed to verify a program execution's proof.
    ///
    /// Prepares the caller so that the caller can call verify on a simple program
    /// execution. Specifically, given an inner program, inner public input, inner
    /// nondeterminism, and stark parameters; produce the proof, and use it to
    /// populate non-determism (both memory and streams). Returns the claim that
    /// the caller will then have to put into memory. Proof is stored on first
    /// address of the ND-memory region.
    pub fn prove_and_get_non_determinism_and_claim(
        inner_program: Program,
        inner_public_input: &[BFieldElement],
        inner_nondeterminism: NonDeterminism,
        stark: &Stark,
    ) -> (NonDeterminism, Claim, BFieldElement) {
        println!("Generating proof for non-determinism");

        let inner_input = inner_public_input.to_vec();
        let claim = Claim::about_program(&inner_program).with_input(inner_input.clone());
        let (aet, inner_output) =
            VM::trace_execution(inner_program, inner_input.into(), inner_nondeterminism).unwrap();
        let obligations = Obligation::decode_stream(&aet.obligation_stream).unwrap();
        let claim = claim
            .with_output(inner_output)
            .with_obligations(obligations);

        triton_vm::profiler::start("inner program");
        let seed = [
            227, 232, 115, 183, 84, 194, 68, 59, 166, 60, 140, 218, 88, 117, 227, 129, 10, 121,
            108, 40, 65, 125, 143, 31, 155, 128, 202, 75, 218, 44, 120, 170,
        ];
        let prover = Prover::new(*stark).set_randomness_seed_which_may_break_zero_knowledge(seed);
        let proof = prover.prove(&claim, &aet).unwrap();
        let profile = triton_vm::profiler::finish();
        let padded_height = proof.padded_height().unwrap();
        let report = profile
            .with_cycle_count(aet.processor_trace.nrows())
            .with_padded_height(padded_height)
            .with_ldt_domain_len(stark.ldt(padded_height).unwrap().initial_domain().len());
        println!("Done generating proof for non-determinism");
        println!("{report}");

        assert!(
            stark.verify(&claim, &proof).is_ok(),
            "Proof from TVM must verify through TVM"
        );

        maybe_write_tvm_output_to_disk(stark, &claim, &proof);

        let mut nondeterminism = NonDeterminism::new(vec![]);
        let stark_verify = StarkVerify {
            stark: *stark,
            memory_layout: MemoryLayout::conventional_static(),
            defer_air: false,
        };

        // Verify nd-digest count
        let actual_num_extracted_digests = stark_verify
            .extract_nondeterministic_digests(&proof, &claim)
            .len();
        let expected_num_extracted_digests =
            stark_verify.number_of_nondeterministic_digests_consumed(&proof, &claim);
        assert_eq!(
            actual_num_extracted_digests, expected_num_extracted_digests,
            "Number of extracted digests must match expected value"
        );

        stark_verify.update_nondeterminism(&mut nondeterminism, &proof, &claim);
        let proof_hints_pointer =
            write_proof_and_hints(&stark_verify, &mut nondeterminism.ram, &proof, &claim);

        (nondeterminism, claim, proof_hints_pointer)
    }

    /// Write the proof to memory at address 0, and its proof hints right after
    /// it. Returns the address of the proof hints.
    pub fn write_proof_and_hints(
        snippet: &StarkVerify,
        memory: &mut HashMap<BFieldElement, BFieldElement>,
        proof: &Proof,
        claim: &Claim,
    ) -> BFieldElement {
        let proof_hints_pointer = encode_to_memory(
            memory,
            FIRST_NON_DETERMINISTICALLY_INITIALIZED_MEMORY_ADDRESS,
            proof,
        );
        snippet
            .proof_hints(proof, claim)
            .write_to_memory(memory, proof_hints_pointer);
        proof_hints_pointer
    }

    #[macro_rules_attr::apply(test)]
    fn verify_two_proofs() {
        // One linked verifier, called twice, each time with its own proof
        // hints.
        let stark = Stark::default().with_ldt_choice(LdtChoice::Stir);
        let stark_snippet = StarkVerify::new_with_dynamic_layout(stark);

        let mut library = Library::new();
        let stark_verify = library.import(Box::new(stark_snippet));

        let inner_input_1 = bfe_vec![3];
        let factorial_program = factorial_program_with_io();
        let (aet_1, inner_output_1) = VM::trace_execution(
            factorial_program.clone(),
            inner_input_1.clone().into(),
            [].into(),
        )
        .unwrap();
        let claim_1 = Claim::about_program(&factorial_program)
            .with_input(inner_input_1.clone())
            .with_output(inner_output_1.clone());
        let proof_1 = stark.prove(&claim_1, &aet_1).unwrap();
        let padded_height_1 = proof_1.padded_height().unwrap();
        println!("padded_height_1: {padded_height_1}");

        let inner_input_2 = bfe_vec![25];
        let (aet_2, inner_output_2) = VM::trace_execution(
            factorial_program.clone(),
            inner_input_2.clone().into(),
            [].into(),
        )
        .unwrap();
        let claim_2 = Claim::about_program(&factorial_program)
            .with_input(inner_input_2.clone())
            .with_output(inner_output_2.clone());
        let proof_2 = stark.prove(&claim_2, &aet_2).unwrap();
        let padded_height_2 = proof_2.padded_height().unwrap();
        println!("padded_height_2: {padded_height_2}");

        let mut memory = HashMap::<BFieldElement, BFieldElement>::new();
        let outer_input = vec![];
        let proof_1_pointer = FIRST_NON_DETERMINISTICALLY_INITIALIZED_MEMORY_ADDRESS;
        let claim_1_pointer = encode_to_memory(&mut memory, proof_1_pointer, &proof_1);
        let proof_2_pointer = encode_to_memory(&mut memory, claim_1_pointer, &claim_1);
        let claim_2_pointer = encode_to_memory(&mut memory, proof_2_pointer, &proof_2);
        let hints_1_pointer = encode_to_memory(&mut memory, claim_2_pointer, &claim_2);
        let hints_2_pointer = stark_snippet
            .proof_hints(&proof_1, &claim_1)
            .write_to_memory(&mut memory, hints_1_pointer);
        stark_snippet
            .proof_hints(&proof_2, &claim_2)
            .write_to_memory(&mut memory, hints_2_pointer);

        let mut outer_nondeterminism = NonDeterminism::new(vec![]).with_ram(memory);
        let num_nd_digests_before = outer_nondeterminism.digests.len();
        stark_snippet.update_nondeterminism(&mut outer_nondeterminism, &proof_1, &claim_1);
        stark_snippet.update_nondeterminism(&mut outer_nondeterminism, &proof_2, &claim_2);
        let num_nd_digests_after = outer_nondeterminism.digests.len();

        assert_eq!(
            num_nd_digests_after - num_nd_digests_before,
            stark_snippet.number_of_nondeterministic_digests_consumed(&proof_1, &claim_1)
                + stark_snippet.number_of_nondeterministic_digests_consumed(&proof_2, &claim_2)
        );

        let verify_two_proofs_program = triton_asm! {
            push {claim_1_pointer}
            push {proof_1_pointer}
            push {hints_1_pointer}
            call {stark_verify}
            push {claim_2_pointer}
            push {proof_2_pointer}
            push {hints_2_pointer}
            call {stark_verify}
            halt
            {&library.all_imports()}
        };

        let program = Program::new(&verify_two_proofs_program);
        let vm_state = VMState::new(
            program.clone(),
            outer_input.clone().into(),
            outer_nondeterminism.clone(),
        );
        maybe_write_debuggable_vm_state_to_disk(&vm_state);
        VM::run(program, outer_input.into(), outer_nondeterminism)
            .expect("could not verify two STARK proofs");

        println!(
            "fact({}) == {} ∧ fact({}) == {}",
            inner_input_1[0], inner_output_1[0], inner_input_2[0], inner_output_2[0]
        );

        assert_ne!(
            padded_height_1, padded_height_2,
            "proofs do not have different padded heights"
        );
    }
}

#[cfg(test)]
mod benches {
    use benches::tests::factorial_program_with_io;
    use benches::tests::prove_and_get_non_determinism_and_claim;
    use benches::tests::write_proof_and_hints;
    use num_traits::ConstZero;

    use super::*;
    use crate::generate_full_profile;
    use crate::linker::execute_bench;
    use crate::snippet_bencher::NamedBenchmarkResult;
    use crate::snippet_bencher::write_benchmarks;
    use crate::test_helpers::prepend_program_with_stack_setup;
    use crate::test_prelude::*;
    use crate::verifier::claim::shared::insert_claim_into_static_memory;

    #[ignore = "Used for profiling the verification of a proof stored on disk."]
    #[macro_rules_attr::apply(test)]
    fn profile_from_stored_proof_output() {
        use std::fs::File;
        let stark = File::open("stark.json").expect("stark file should open read only");
        let stark: Stark = serde_json::from_reader(stark).unwrap();
        let claim_file = File::open("claim.json").expect("claim file should open read only");
        let claim_for_proof: Claim = serde_json::from_reader(claim_file).unwrap();
        let proof = File::open("proof.json").expect("proof file should open read only");
        let proof: Proof = serde_json::from_reader(proof).unwrap();

        let snippet = StarkVerify {
            stark,
            memory_layout: MemoryLayout::conventional_static(),
            defer_air: false,
        };
        let mut nondeterminism = NonDeterminism::new(vec![]);
        snippet.update_nondeterminism(&mut nondeterminism, &proof, &claim_for_proof);
        let proof_hints_pointer =
            write_proof_and_hints(&snippet, &mut nondeterminism.ram, &proof, &claim_for_proof);

        let (claim_pointer, claim_size) =
            insert_claim_into_static_memory(&mut nondeterminism.ram, &claim_for_proof);

        let default_proof_pointer = BFieldElement::ZERO;

        let init_stack = [
            snippet.init_stack_for_isolated_run(),
            vec![claim_pointer, default_proof_pointer, proof_hints_pointer],
        ]
        .concat();
        let code = snippet.link_for_isolated_run_populated_static_memory(claim_size);
        let program = prepend_program_with_stack_setup(&init_stack, &Program::new(&code));

        let name = snippet.entrypoint();
        let profile = generate_full_profile(
            &name,
            program,
            &PublicInput::new(claim_for_proof.input),
            &nondeterminism,
        );
        println!("{profile}");
    }

    #[ignore = "prints a profile; for performance work"]
    #[macro_rules_attr::apply(test)]
    fn profile_small_default_stark() {
        let mut stark = Stark::default().with_ldt_choice(LdtChoice::Stir);
        if std::env::var("PROVEN").is_ok() {
            stark = stark.with_soundness(triton_vm::low_degree_test::ProximityRegime::Proven);
        }
        let factorial_argument = std::env::var("FACT").map_or(3, |v| v.parse().unwrap());
        let (mut non_determinism, claim_for_proof, proof_hints_pointer) =
            prove_and_get_non_determinism_and_claim(
                factorial_program_with_io(),
                &[bfe!(factorial_argument)],
                NonDeterminism::default(),
                &stark,
            );
        let claim_pointer = BFieldElement::new(1 << 30);
        encode_to_memory(&mut non_determinism.ram, claim_pointer, &claim_for_proof);
        let snippet = StarkVerify {
            stark,
            memory_layout: MemoryLayout::conventional_static(),
            defer_air: false,
        };
        let init_stack = [
            snippet.init_stack_for_isolated_run(),
            vec![claim_pointer, BFieldElement::ZERO, proof_hints_pointer],
        ]
        .concat();
        let program = prepend_program_with_stack_setup(
            &init_stack,
            &Program::new(&snippet.link_for_isolated_run()),
        );
        // cycle count at every entry of a round of the low-degree test
        let needles = [
            "_fri_verify_query_phase_main_loop",
            "_fri_verify",
            "_stir_verify_round_loop",
            "_stir_verify_final_round",
            "_stir_verify",
        ];
        let mut vm_state = triton_vm::vm::VMState::new(
            program.clone(),
            PublicInput::new(claim_for_proof.input.clone()),
            non_determinism.clone(),
        );
        let mut depth_of_ldt = None;
        while !vm_state.halting {
            let label = program.label_for_address(vm_state.instruction_pointer as u64);
            if needles.iter().any(|n| label.ends_with(n)) {
                println!("ROUND-MARK {:>8} {label}", vm_state.cycle_count);
                if depth_of_ldt.is_none()
                    && (label.ends_with("_fri_verify") || label.ends_with("_stir_verify"))
                {
                    depth_of_ldt = Some(vm_state.jump_stack.len());
                }
            }
            vm_state.step().unwrap();
            if depth_of_ldt.is_some_and(|d| vm_state.jump_stack.len() < d) {
                println!("ROUND-MARK {:>8} return", vm_state.cycle_count);
                depth_of_ldt = Some(0);
            }
        }

        let profile = generate_full_profile(
            &snippet.entrypoint(),
            program,
            &PublicInput::new(claim_for_proof.input),
            &non_determinism,
        );
        println!("{profile}");
    }

    #[macro_rules_attr::apply(test)]
    fn benchmark_small_default_stark_static_memory() {
        benchmark_verifier(
            3,
            1 << 8,
            Stark::default().with_ldt_choice(LdtChoice::Stir),
            MemoryLayout::conventional_static(),
        );
        benchmark_verifier(
            80,
            1 << 10,
            Stark::default().with_ldt_choice(LdtChoice::Stir),
            MemoryLayout::conventional_static(),
        );
    }

    #[macro_rules_attr::apply(test)]
    fn benchmark_small_default_stark_dynamic_memory() {
        benchmark_verifier(
            3,
            1 << 8,
            Stark::default().with_ldt_choice(LdtChoice::Stir),
            MemoryLayout::conventional_dynamic(),
        );
        benchmark_verifier(
            80,
            1 << 10,
            Stark::default().with_ldt_choice(LdtChoice::Stir),
            MemoryLayout::conventional_dynamic(),
        );
    }

    #[ignore = "Takes a fairly long time. Intended to find optimal FRI expansion factor."]
    #[macro_rules_attr::apply(test)]
    fn small_benchmark_different_fri_expansion_factors() {
        for log2_of_fri_expansion_factor in 1..=5 {
            let stark =
                Stark::new(160, log2_of_fri_expansion_factor).with_ldt_choice(LdtChoice::Stir);
            benchmark_verifier(10, 1 << 8, stark, MemoryLayout::conventional_static());
            benchmark_verifier(40, 1 << 9, stark, MemoryLayout::conventional_static());
            benchmark_verifier(80, 1 << 10, stark, MemoryLayout::conventional_static());
        }
    }

    #[ignore = "Takes a very long time. Intended to find optimal FRI expansion factor. Make sure to run
       with `RUSTFLAGS=\"-C opt-level=3 -C debug-assertions=no\"`"]
    #[macro_rules_attr::apply(test)]
    fn big_benchmark_different_fri_expansion_factors() {
        let mem_layout = MemoryLayout::conventional_static();
        for log2_of_fri_expansion_factor in 2..=3 {
            let stark =
                Stark::new(160, log2_of_fri_expansion_factor).with_ldt_choice(LdtChoice::Stir);
            benchmark_verifier(25600, 1 << 19, stark, mem_layout);
            benchmark_verifier(51200, 1 << 20, stark, mem_layout);
            benchmark_verifier(102400, 1 << 21, stark, mem_layout);
        }
    }

    #[ignore = "Intended to generate data about verifier table heights as a function of inner padded
       height. Make sure to run with `RUSTFLAGS=\"-C opt-level=3 -C debug-assertions=no\"`"]
    #[macro_rules_attr::apply(test)]
    fn benchmark_verification_as_a_function_of_inner_padded_height() {
        for (fact_arg, expected_inner_padded_height) in [
            (10, 1 << 8),
            (40, 1 << 9),
            (80, 1 << 10),
            (100, 1 << 11),
            (200, 1 << 12),
            (400, 1 << 13),
            (800, 1 << 14),
            (1600, 1 << 15),
            (3200, 1 << 16),
            (6400, 1 << 17),
            (12800, 1 << 18),
            (25600, 1 << 19),
            (51200, 1 << 20),
            (102400, 1 << 21),
        ] {
            benchmark_verifier(
                fact_arg,
                expected_inner_padded_height,
                Stark::default().with_ldt_choice(LdtChoice::Stir),
                MemoryLayout::conventional_static(),
            );
        }
    }

    fn benchmark_verifier(
        factorial_argument: u32,
        inner_padded_height: usize,
        stark: Stark,
        mem_layout: MemoryLayout,
    ) {
        let (mut non_determinism, claim_for_proof, proof_hints_pointer) =
            prove_and_get_non_determinism_and_claim(
                factorial_program_with_io(),
                &[bfe!(factorial_argument)],
                NonDeterminism::default(),
                &stark,
            );

        let claim_pointer = BFieldElement::new(1 << 30);
        encode_to_memory(&mut non_determinism.ram, claim_pointer, &claim_for_proof);

        let default_proof_pointer = BFieldElement::ZERO;

        let snippet = StarkVerify {
            stark,
            memory_layout: mem_layout,
            defer_air: false,
        };

        let init_stack = [
            snippet.init_stack_for_isolated_run(),
            vec![claim_pointer, default_proof_pointer, proof_hints_pointer],
        ]
        .concat();
        let code = snippet.link_for_isolated_run();
        let benchmark = execute_bench(&code, &init_stack, vec![], non_determinism.clone(), None);
        let benchmark = NamedBenchmarkResult {
            name: format!(
                "{}_inner_padded_height_{}_ldt_exp_{}",
                snippet.entrypoint(),
                inner_padded_height,
                1 << stark.log2_ldt_expansion_factor
            ),
            benchmark_result: benchmark,
            case: BenchmarkCase::CommonCase,
        };

        write_benchmarks(vec![benchmark]);

        let program = prepend_program_with_stack_setup(&init_stack, &Program::new(&code));
        let name = snippet.entrypoint();
        let profile = generate_full_profile(
            &name,
            program,
            &PublicInput::new(claim_for_proof.input),
            &non_determinism,
        );
        println!("{profile}");
    }
}
