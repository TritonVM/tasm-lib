//! Verification of main and auxiliary table rows that arrive as secret input,
//! with `x_absorb_horner3`.

use triton_vm::prelude::*;
use triton_vm::table::master_table::MasterAuxTable;
use triton_vm::table::master_table::MasterMainTable;
use triton_vm::table::master_table::merkle_leaf_words;
use twenty_first::math::x_field_element::EXTENSION_DEGREE;
use twenty_first::tip5::RATE;

use crate::prelude::*;
use crate::verifier::master_table::verify_table_rows::ColumnType;

/// Like [`VerifyTableRows`](super::verify_table_rows::VerifyTableRows) for the
/// main or the auxiliary table, but each row's leaf words come from secret
/// input, as [`secret_input_for_rows`] lays them out, and are hashed with
/// `x_absorb_horner3`, which also batches them at α, the extension field
/// element at `alpha_address`. The batched value,
/// `Σ_k e_k·α^k` over the packed elements `e_k` of the row, overwrites the
/// first three words of the row's slot in the list `*table_rows`, which must
/// have the length of a row; the row in that slot is never read.
#[derive(Debug, Copy, Clone)]
pub struct VerifyDivinedTableRows {
    pub column_type: ColumnType,
    pub alpha_address: BFieldElement,
}

/// The largest Merkle tree height that [`VerifyDivinedTableRows`] accepts.
const MAX_HEIGHT: usize = 31;

impl VerifyDivinedTableRows {
    fn row_size(&self) -> usize {
        match self.column_type {
            ColumnType::Main => MasterMainTable::NUM_COLUMNS,
            ColumnType::Aux => MasterAuxTable::NUM_COLUMNS * EXTENSION_DEGREE,
            ColumnType::Quotient => panic!("quotient rows are not divined"),
        }
    }

    /// The number of `x_absorb_horner3` per row.
    fn num_chunks(&self) -> usize {
        (merkle_leaf_words(&vec![bfe!(0); self.row_size()]).len() + 1) / RATE
    }
}

/// The secret input that [`VerifyDivinedTableRows`] reads for the given rows,
/// each given as its words: per row, the first chunk of 10 words of the
/// padded leaf, reversed, for `divine 5 divine 5`; the other chunks in order,
/// for `x_absorb_horner3`; and 10 zeros, which the last `x_absorb_horner3`
/// divines.
pub fn secret_input_for_rows(rows: &[Vec<BFieldElement>]) -> Vec<BFieldElement> {
    let mut tokens = vec![];
    for row in rows {
        let words = [merkle_leaf_words(row), vec![bfe!(1)]].concat();
        let mut chunks = words.chunks(RATE);
        tokens.extend(chunks.next().unwrap().iter().rev());
        for chunk in chunks {
            tokens.extend(chunk);
        }
        tokens.extend([bfe!(0); RATE]);
    }
    tokens
}

impl BasicSnippet for VerifyDivinedTableRows {
    fn parameters(&self) -> Vec<(DataType, String)> {
        vec![
            (DataType::U32, "num_combination_codeword_checks".to_owned()),
            (DataType::U32, "merkle_tree_height".to_owned()),
            (DataType::VoidPointer, "*merkle_tree_root".to_owned()),
            (DataType::VoidPointer, "*fri_revealed".to_owned()),
            (DataType::VoidPointer, "*table_rows".to_owned()),
        ]
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        vec![]
    }

    fn entrypoint(&self) -> String {
        format!(
            "tasmlib_verifier_master_table_verify_divined_{}_table_rows",
            self.column_type
        )
    }

    fn code(&self, _: &mut Library) -> Vec<LabelledInstruction> {
        let entrypoint = self.entrypoint();
        let size = self.row_size();
        let absorb = vec![triton_instr!(x_absorb_horner3); self.num_chunks()];

        let loop_label = |h: usize| format!("{entrypoint}_loop_over_rows_height_{h}");
        let loop_over_rows = |h: usize| {
            let loop_over_rows_label = loop_label(h);
            let auth_path = triton_asm![merkle_step; h];
            triton_asm!(
            // Invariant: _ num_leaves *merkle_tree_root *fri_revealed_leaf_index *rows_end *row [mt_root]
            {loop_over_rows_label}:
                sponge_init
                push {self.alpha_address + bfe!(2)} read_mem 3 pop 1
                push 0 push 0 push 0
                divine 5 divine 5
                {&absorb}
                pop 5 pop 5
                // _ num_leaves *mtr *fri *rows_end *row [mt_root] [α] [acc]
                dup 11 write_mem 3
                // _ num_leaves *mtr *fri *rows_end *row [mt_root] [α] (*row + 3)
                addi {size - EXTENSION_DEGREE}
                swap 9 pop 4
                // _ num_leaves *mtr *fri *rows_end *row_next [mt_root]

                dup 7
                read_mem 1
                addi {EXTENSION_DEGREE + 2}
                swap 9
                pop 1
                dup 10
                add
                // _ num_leaves *mtr *fri_next *rows_end *row_next [mt_root] node_index

                sponge_squeeze
                place 9 place 9 place 9 place 9 place 9
                pop 5
                // _ num_leaves *mtr *fri_next *rows_end *row_next [mt_root] 1 node_index [row_digest]

                {&auth_path}
                pick 5 pop 1
                assert_vector error_id 40
                recurse_or_return
            )
        };
        let loops = (0..=MAX_HEIGHT)
            .flat_map(loop_over_rows)
            .collect::<Vec<_>>();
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
                    dup 9 push {1_u64 << mid} lt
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
        let dispatch = triton_asm!(call {node_label(0, MAX_HEIGHT)});

        triton_asm!(
            // _ num_combination_codeword_checks merkle_tree_height *merkle_tree_root *fri_revealed *table_rows
            {entrypoint}:
                swap 1
                addi {1 + EXTENSION_DEGREE}
                swap 1
                read_mem 1
                addi 2
                swap 1
                dup 5
                eq
                assert error_id 41
                // _ num_checks merkle_tree_height *merkle_tree_root (*fri_revealed_first_elem.0) *table_rows[0]

                swap 3
                push 2
                pow
                place 4
                pick 3
                push {size}
                mul
                dup 3
                add
                pick 3
                // _ num_leaves *merkle_tree_root (*fri_revealed_first_elem.0) *rows_end *table_rows[0]

                dup 3
                addi {Digest::LEN - 1}
                read_mem {Digest::LEN}
                pop 1

                {&dispatch}
                dup 6 dup 6 eq assert error_id 42
                pop 5
                pop 5
                return

            {&nodes}
            {&loops}
        )
    }
}
