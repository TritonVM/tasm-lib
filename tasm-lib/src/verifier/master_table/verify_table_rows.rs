use strum::Display;
use strum::EnumIter;
use triton_vm::prelude::*;
use triton_vm::table::NUM_RANDOMIZED_QUOTIENT_SEGMENTS;
use triton_vm::table::master_table::MasterAuxTable;
use triton_vm::table::master_table::MasterMainTable;
use twenty_first::math::x_field_element::EXTENSION_DEGREE;

use crate::prelude::*;
use itertools::Itertools;
use twenty_first::tip5::RATE;

#[derive(Debug, Copy, Clone, Display, EnumIter)]
pub enum ColumnType {
    Main,
    Aux,
    Quotient,
}

/// Crashes the VM is the table rows do not authenticate against the provided Merkle root
/// First hashes the rows, then verifies that the digests belong in the Merkle tree.
#[derive(Debug, Copy, Clone)]
pub struct VerifyTableRows {
    pub column_type: ColumnType,
}

impl VerifyTableRows {
    pub fn new(column_type: ColumnType) -> Self {
        Self { column_type }
    }
}

impl VerifyTableRows {
    pub fn row_size(&self) -> usize {
        match self.column_type {
            ColumnType::Main => MasterMainTable::NUM_COLUMNS,
            ColumnType::Aux => MasterAuxTable::NUM_COLUMNS * EXTENSION_DEGREE,
            ColumnType::Quotient => NUM_RANDOMIZED_QUOTIENT_SEGMENTS * EXTENSION_DEGREE,
        }
    }
}

/// The largest Merkle tree height that [`VerifyTableRows`] accepts.
// ponytail: 31, not 32, so that `num_leaves` is a u32 for `lt`; 2^28 padded
// height with expansion factor 4 needs height 31.
const MAX_HEIGHT: usize = 31;

impl BasicSnippet for VerifyTableRows {
    fn parameters(&self) -> Vec<(DataType, String)> {
        vec![
            (DataType::U32, "num_combination_codeword_checks".to_owned()),
            (DataType::U32, "merkle_tree_height".to_owned()),
            (DataType::VoidPointer, "*merkle_tree_root".to_owned()),
            (DataType::VoidPointer, "*fri_revealed".to_owned()),
            // type of {main|aux|quot} table rows i
            // `Vec<[{BaseFieldElement, XFieldElement, XFieldElement}: COLUMN_COUNT]>` but encoded
            // in memory as a flat structure. So I'm not sure what type to use here. Anyway, it's
            // certainly a list.
            (DataType::VoidPointer, "*table_rows".to_owned()),
        ]
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        vec![]
    }

    fn entrypoint(&self) -> String {
        format!(
            "tasmlib_verifier_master_table_verify_{}_table_rows",
            self.column_type
        )
    }

    fn code(&self, library: &mut Library) -> Vec<LabelledInstruction> {
        let entrypoint = self.entrypoint();
        let size = self.row_size();
        let absorb_full_chunks = triton_asm![sponge_absorb_mem; size / RATE];

        // The last chunk of a row is its last `r` words followed by the padding
        // of `hash_varlen`, a one and zeros. A static buffer holds that padding
        // from word `r` on; per row, the last `r` words are copied into it and
        // the buffer is absorbed from memory.
        let r = size % RATE;
        let buffer = library.kmalloc(RATE.try_into().unwrap()).write_address();
        let padding = [vec![bfe!(1)], vec![bfe!(0); RATE - r - 1]].concat();
        let write_padding = padding
            .chunks(5)
            .enumerate()
            .flat_map(|(i, chunk)| {
                let pushes = chunk
                    .iter()
                    .rev()
                    .flat_map(|&w| triton_asm!(push { w }))
                    .collect_vec();
                let address = buffer + bfe!((r + 5 * i) as u64);
                triton_asm!({&pushes} push {address} write_mem {chunk.len()} pop 1)
            })
            .collect_vec();
        let read_r = (0..r)
            .collect_vec()
            .chunks(5)
            .flat_map(|chunk| triton_asm!(read_mem {chunk.len()}))
            .collect_vec();
        let write_r = (0..r)
            .collect_vec()
            .chunks(5)
            .flat_map(|chunk| triton_asm!(write_mem {chunk.len()}))
            .collect_vec();
        let copy_last_words = if r == 0 {
            // _ g g g g p
            triton_asm!(place 4 push { buffer })
        } else {
            triton_asm!(
                // _ g g g g p
                dup 0 addi {r - 1} {&read_r} pop 1
                push {buffer} {&write_r}
                // _ g g g g p (buffer + r)
                pick 1 addi {r} place 5
                addi {-(r as i64)}
            )
        };
        let absorb_last_chunk = triton_asm!(
            // _ g g g g p, p the address of the last r words
            {&copy_last_words}
            // _ (p + r) g g g g buffer
            sponge_absorb_mem
            pop 5
            // _ (p + r)
        );

        // One row loop per tree height, with the authentication path unrolled.
        // The loops share the hashing of a row, which they call, so that the
        // program holds it once. The loop ends by comparing the row pointer
        // with the end of the rows, so that `recurse_or_return` controls it.
        // ponytail: heights 0..=MAX_HEIGHT cover every domain of the field.
        let hash_row_label = format!("{entrypoint}_hash_row");
        let hash_row = triton_asm!(
            // _ num_leaves *mtr *fri *rows_end *row [mt_root]
            // → _ num_leaves *mtr *fri_next *rows_end *row_next [mt_root] 1 node_index [row_digest]
            {hash_row_label}:
                sponge_init
                push 0 push 0 push 0 push 0
                pick 9
                // _ num_leaves *mtr *fri *rows_end [mt_root] g g g g *row
                {&absorb_full_chunks}
                {&absorb_last_chunk}
                place 5
                // _ num_leaves *mtr *fri *rows_end *row_next [mt_root]

                dup 7
                read_mem 1
                addi {EXTENSION_DEGREE + 2}
                swap 9
                pop 1
                // _ num_leaves *mtr *fri_next *rows_end *row_next [mt_root] fri_revealed_leaf_index
                dup 10
                add
                // _ num_leaves *mtr *fri_next *rows_end *row_next [mt_root] node_index

                sponge_squeeze
                place 9 place 9 place 9 place 9 place 9
                pop 5
                return
        );
        let loop_label = |h: usize| format!("{entrypoint}_loop_over_rows_height_{h}");
        let loop_over_rows = |h: usize| {
            let loop_over_rows_label = loop_label(h);
            let auth_path = triton_asm![merkle_step; h];
            triton_asm!(
            // Invariant: _ num_leaves *merkle_tree_root *fri_revealed_leaf_index *rows_end *row [mt_root]
            {loop_over_rows_label}:
                call {hash_row_label}
                // _ num_leaves *mtr *fri_next *rows_end *row_next [mt_root] 1 node_index [row_digest]

                {&auth_path}
                // _ num_leaves *mtr *fri_next *rows_end *row_next [mt_root] 1 1 [calculated_root]

                pick 5 pop 1
                assert_vector error_id 40
                // _ num_leaves *mtr *fri_next *rows_end *row_next [mt_root]

                recurse_or_return
            )
        };
        let loops = (0..=MAX_HEIGHT)
            .flat_map(loop_over_rows)
            .collect::<Vec<_>>();
        // Binary search over the heights `lo..=hi`: calls the row loop of
        // the height with `2^height = num_leaves`.
        let node_label = |lo: usize, hi: usize| {
            if lo == hi {
                loop_label(lo)
            } else {
                format!("{entrypoint}_dispatch_{lo}_{hi}")
            }
        };
        let mut nodes = vec![];
        let mut pending = vec![(0, MAX_HEIGHT)];
        while let Some((lo, hi)) = pending.pop() {
            if lo == hi {
                continue;
            }
            let mid = (lo + hi) / 2;
            let (upper, lower) = (node_label(mid + 1, hi), node_label(lo, mid));
            let then = format!("{}_then", node_label(lo, hi));
            nodes.extend(triton_asm!(
                {node_label(lo, hi)}:
                    dup 9 push {1_u64 << mid} lt  // height > mid
                    push 1 swap 1
                    skiz call {then}
                    skiz call {lower}
                    return
                {then}:
                    pop 1
                    call {upper}
                    push 0
                    return
            ));
            pending.extend([(lo, mid), (mid + 1, hi)]);
        }
        let root = node_label(0, MAX_HEIGHT);
        let dispatch = triton_asm!(call { root });

        triton_asm!(
            // _ num_combination_codeword_checks merkle_tree_height *merkle_tree_root *fri_revealed *table_rows
            {entrypoint}:
                {&write_padding}
                swap 1
                addi {1 + EXTENSION_DEGREE}
                swap 1
                // _ num_combination_codeword_checks merkle_tree_height *merkle_tree_root (*fri_revealed_first_elem.0) *table_rows

                // Verify length of `rows`
                read_mem 1
                addi 2
                swap 1
                // _ num_combination_codeword_checks merkle_tree_height *merkle_tree_root (*fri_revealed_first_elem.0) *table_rows[0] length

                dup 5
                eq
                assert error_id 41
                // _ num_combination_codeword_checks merkle_tree_height *merkle_tree_root (*fri_revealed_first_elem.0) *table_rows[0]

                swap 3
                push 2
                pow
                // _ num_combination_codeword_checks *table_rows[0] *merkle_tree_root (*fri_revealed_first_elem.0) num_leaves

                place 4
                pick 3
                push {size}
                mul
                dup 3
                add
                // _ num_leaves *table_rows[0] *merkle_tree_root (*fri_revealed_first_elem.0) *rows_end

                pick 3
                // _ num_leaves *merkle_tree_root (*fri_revealed_first_elem.0) *rows_end *table_rows[0]

                dup 3
                addi {Digest::LEN - 1}
                read_mem {Digest::LEN}
                pop 1
                // _ num_leaves *merkle_tree_root (*fri_revealed_first_elem.0) *rows_end *table_rows[0] [mt_root]

                {&dispatch}
                // all rows are verified, also when no height matched
                dup 6 dup 6 eq assert error_id 42
                // _ num_leaves *merkle_tree_root *fri_revealed_next *rows_end *rows_end [mt_root]

                pop 5
                pop 5
                // _

                return

            {&nodes}
            {&loops}
            {&hash_row}
        )
    }
}

#[cfg(test)]
mod tests {
    use twenty_first::math::other::random_elements;
    use twenty_first::prelude::*;
    use twenty_first::tip5::RATE;

    use super::*;
    use crate::memory::encode_to_memory;
    use crate::rust_shadowing_helper_functions::list::list_insert;
    use crate::test_prelude::*;

    #[macro_rules_attr::apply(test)]
    fn verify_table_pbt_main() {
        ShadowedProcedure::new(VerifyTableRows {
            column_type: ColumnType::Main,
        })
        .test()
    }

    #[macro_rules_attr::apply(test)]
    fn verify_table_pbt_aux() {
        ShadowedProcedure::new(VerifyTableRows {
            column_type: ColumnType::Aux,
        })
        .test()
    }

    #[macro_rules_attr::apply(test)]
    fn verify_table_pbt_quot() {
        ShadowedProcedure::new(VerifyTableRows {
            column_type: ColumnType::Quotient,
        })
        .test()
    }

    mod negative_tests {
        use strum::IntoEnumIterator;
        use tasm_lib::test_helpers::test_assertion_failure;

        use super::*;

        #[macro_rules_attr::apply(proptest(cases = 50))]
        fn verify_bad_auth_path_crashes_vm(seed: [u8; 32]) {
            let mut rng = StdRng::from_seed(seed);
            let snippets = ColumnType::iter().map(|column_type| VerifyTableRows { column_type });

            for snippet in snippets {
                let mut init_state = snippet.pseudorandom_initial_state(seed, None);
                let num_digests = init_state.nondeterminism.digests.len();
                init_state.nondeterminism.digests[rng.random_range(0..num_digests)] = rng.random();

                test_assertion_failure(&ShadowedProcedure::new(snippet), init_state.into(), &[40]);
            }
        }

        #[macro_rules_attr::apply(proptest(cases = 50))]
        fn verify_bad_row_list_length(seed: [u8; 32]) {
            let snippets = ColumnType::iter().map(|column_type| VerifyTableRows { column_type });
            for snippet in snippets {
                let mut init_state = snippet.pseudorandom_initial_state(seed, None);

                // Mutate `num_combination_codeword_checks` to make it invalid
                let init_stack_length = init_state.stack.len();
                init_state.stack[init_stack_length - 5].increment();

                test_assertion_failure(&ShadowedProcedure::new(snippet), init_state.into(), &[41]);
            }
        }
    }

    // TODO: Add negative tests, to verify that VM crashes if fed a leaf index that's not a valid
    // u32.

    impl Procedure for VerifyTableRows {
        fn rust_shadow(
            &self,
            stack: &mut Vec<BFieldElement>,
            memory: &mut HashMap<BFieldElement, BFieldElement>,
            nondeterminism: &NonDeterminism,
            _public_input: &[BFieldElement],
            sponge_arg: &mut Option<Tip5>,
        ) -> Result<Vec<BFieldElement>, RustShadowError> {
            fn verify_one_row(
                leaf_index: u32,
                merkle_root: Digest,
                merkle_tree_height: u32,
                authentication_path: Vec<Digest>,
                row: &[BFieldElement],
                sponge: &mut Tip5,
            ) -> Result<(), RustShadowError> {
                // We define a local hash_varlen to be able to simulate what happens to the sponge,
                // as this is required by the test framework.
                fn local_hash_varlen(input: &[BFieldElement], sponge: &mut Tip5) -> Digest {
                    *sponge = Tip5::init();
                    sponge.pad_and_absorb_all(input);
                    let produce: [BFieldElement; RATE] = sponge.squeeze();

                    Digest::new((&produce[..Digest::LEN]).try_into().unwrap())
                }

                let leaf_digest = local_hash_varlen(row, sponge);
                let merkle_tree_inclusion_proof = MerkleTreeInclusionProof {
                    tree_height: merkle_tree_height,
                    indexed_leafs: vec![(leaf_index as usize, leaf_digest)],
                    authentication_structure: authentication_path,
                };

                merkle_tree_inclusion_proof
                    .verify(merkle_root)
                    .then_some(())
                    .ok_or(RustShadowError::InvalidProof)
            }

            let table_rows_pointer = stack.pop().ok_or(RustShadowError::StackUnderflow)?;
            let fri_revealed_pointer = stack.pop().ok_or(RustShadowError::StackUnderflow)?;
            let merkle_tree_root_pointer = stack.pop().ok_or(RustShadowError::StackUnderflow)?;
            let merkle_tree_height: u32 = stack
                .pop()
                .ok_or(RustShadowError::StackUnderflow)?
                .try_into()
                .map_err(|_| RustShadowError::U64ToU32Error)?;
            let num_combination_codeword_checks: u32 = stack
                .pop()
                .ok_or(RustShadowError::StackUnderflow)?
                .try_into()
                .map_err(|_| RustShadowError::U64ToU32Error)?;

            let merkle_root_innards = (0..Digest::LEN)
                .map(|i| {
                    memory
                        .get(&(merkle_tree_root_pointer + bfe!(i as u32)))
                        .ok_or(RustShadowError::DecodingError)
                        .copied()
                })
                .try_collect::<_, Vec<_>, _>()?;
            let merkle_root = Digest::new(merkle_root_innards.try_into().unwrap());

            // Verify all rows
            let mut sponge = Tip5::init();
            let mut j = 0;
            for i in 0..num_combination_codeword_checks {
                // Read a row from memory
                let row: Vec<_> = (0..self.row_size())
                    .map(|l| {
                        let word_pointer = table_rows_pointer
                            + bfe!(l as u64 + 1 + (self.row_size() as u64) * i as u64);
                        memory
                            .get(&word_pointer)
                            .copied()
                            .ok_or(RustShadowError::DecodingError)
                    })
                    .try_collect()?;

                // Read leaf index as provided by the FRI verifier
                let leaf_index: u32 = nondeterminism
                    .ram
                    .get(&(fri_revealed_pointer + bfe!(4) + BFieldElement::new(i as u64 * 4)))
                    .copied()
                    .ok_or(RustShadowError::DecodingError)?
                    .try_into()
                    .map_err(|_| RustShadowError::U64ToU32Error)?;
                let mut authentication_path = vec![];
                for _ in 0..merkle_tree_height {
                    authentication_path.push(nondeterminism.digests[j]);
                    j += 1;
                }

                verify_one_row(
                    leaf_index,
                    merkle_root,
                    merkle_tree_height,
                    authentication_path,
                    &row,
                    &mut sponge,
                )?;
            }
            *sponge_arg = Some(sponge);

            // The static buffer for the last chunk, the snippet's only static
            // allocation (at -(RATE + 1) in an isolated run), ends up holding the
            // last row's last words and the padding.
            let buffer = -bfe!(RATE as u64 + 1);
            let r = self.row_size() % RATE;
            let row_end = table_rows_pointer
                + bfe!(1 + (self.row_size() as u64) * u64::from(num_combination_codeword_checks));
            for i in 0..RATE {
                let word = if i < r {
                    memory[&(row_end - bfe!((r - i) as u64))]
                } else if i == r {
                    bfe!(1)
                } else {
                    bfe!(0)
                };
                memory.insert(buffer + bfe!(i as u64), word);
            }

            Ok(Vec::new())
        }

        fn pseudorandom_initial_state(
            &self,
            seed: [u8; 32],
            bench_case: Option<BenchmarkCase>,
        ) -> ProcedureInitialState {
            let mut rng = StdRng::from_seed(seed);
            let merkle_tree_height = match bench_case {
                Some(BenchmarkCase::CommonCase) => 17,
                Some(BenchmarkCase::WorstCase) => 22,
                None => rng.random_range(2..7),
            };
            let num_leafs = 1 << merkle_tree_height;
            let num_combination_codeword_checks = 3;
            let mut memory = HashMap::default();

            let rows: Vec<Vec<BFieldElement>> =
                vec![vec![rng.random(); self.row_size()]; num_combination_codeword_checks];
            let leaf_indices: Vec<usize> = (0..num_combination_codeword_checks)
                .map(|_| rng.random_range(0..num_leafs))
                .collect_vec();

            // Construct Merkle tree with specified rows as preimages to the leafs at the specified
            // indices.
            let mut leafs: Vec<Digest> = random_elements(1 << merkle_tree_height);
            for (leaf_index, leaf_preimage) in leaf_indices.iter().zip_eq(rows.iter()) {
                leafs[*leaf_index] = Tip5::hash_varlen(leaf_preimage);
            }

            let merkle_tree = MerkleTree::par_new(&leafs).unwrap();
            let merkle_root = merkle_tree.root();
            let merkle_root_pointer: BFieldElement = rng.random();
            encode_to_memory(&mut memory, merkle_root_pointer, &merkle_root);

            // Insert all rows into memory, as a list
            let row_pointer: BFieldElement = rng.random();
            memory.insert(row_pointer, bfe!(num_combination_codeword_checks as u64));
            let mut j: BFieldElement = bfe!(1);
            for row in rows {
                for word in row {
                    memory.insert(row_pointer + j, word);
                    j.increment();
                }
            }

            let mocked_fri_return_value: Vec<(u32, XFieldElement)> = leaf_indices
                .iter()
                .map(|x| *x as u32)
                .zip((0..num_combination_codeword_checks).map(|_| rng.random()))
                .collect_vec();
            let fri_return_value_pointer = rng.random();
            list_insert(
                fri_return_value_pointer,
                mocked_fri_return_value,
                &mut memory,
            );

            let mut authentication_paths: Vec<Digest> = vec![];
            for leaf_index in leaf_indices {
                authentication_paths
                    .extend(merkle_tree.authentication_structure(&[leaf_index]).unwrap());
            }

            let stack = [
                self.init_stack_for_isolated_run(),
                vec![
                    bfe!(num_combination_codeword_checks as u64),
                    bfe!(merkle_tree_height),
                    merkle_root_pointer,
                    fri_return_value_pointer,
                    row_pointer,
                ],
            ]
            .concat();
            ProcedureInitialState {
                stack,
                nondeterminism: NonDeterminism::default()
                    .with_ram(memory)
                    .with_digests(authentication_paths),
                public_input: vec![],
                sponge: None,
            }
        }
    }
}

#[cfg(test)]
mod benches {
    use super::*;
    use crate::test_prelude::*;

    #[macro_rules_attr::apply(test)]
    fn verify_table_bench_main() {
        ShadowedProcedure::new(VerifyTableRows {
            column_type: ColumnType::Main,
        })
        .bench()
    }

    #[macro_rules_attr::apply(test)]
    fn verify_table_bench_aux() {
        ShadowedProcedure::new(VerifyTableRows {
            column_type: ColumnType::Aux,
        })
        .bench()
    }

    #[macro_rules_attr::apply(test)]
    fn verify_table_bench_quot() {
        ShadowedProcedure::new(VerifyTableRows {
            column_type: ColumnType::Quotient,
        })
        .bench()
    }
}
