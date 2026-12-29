//! Verification of main and auxiliary table rows that arrive as secret input,
//! with `b_absorb_horner10` and `x_absorb_horner3`.

use triton_vm::prelude::*;
use triton_vm::stark::MAIN_LEAF_WORDS;
use triton_vm::table::master_table::MasterAuxTable;
use triton_vm::table::master_table::MasterMainTable;
use triton_vm::table::master_table::merkle_leaf_layout;
use triton_vm::table::master_table::merkle_leaf_words;
use twenty_first::math::x_field_element::EXTENSION_DEGREE;
use twenty_first::tip5::RATE;

use crate::prelude::*;
use crate::verifier::master_table::verify_table_rows::ColumnType;

/// Like [`VerifyTableRows`](super::verify_table_rows::VerifyTableRows) for the
/// main or the auxiliary table, but each row's leaf words come from secret
/// input, as [`secret_input_for_rows`] lays them out, and are hashed with
/// `b_absorb_horner10` (main) or `x_absorb_horner3` (auxiliary), which also
/// batch them at α, the extension field element at `alpha_address`.
///
/// For the main table, the accumulator starts at the extension field element
/// at `main_start_address`, [`main_accumulator_start`], and the batched value
/// of a row, `Σ_j m_j·α^(L - 1 - j)` for L = [`MAIN_LEAF_WORDS`], overwrites
/// the first three words of the row's slot in the list `*table_rows`.
///
/// For the auxiliary table, the accumulator starts from that value in the
/// slot of the same index in the list `*main_rows`, so that the value left in
/// the auxiliary row's slot is the batched value of both rows. The rows in the
/// slots are never read.
///
/// [`main_accumulator_start`]: triton_vm::stark::main_accumulator_start
#[derive(Debug, Copy, Clone)]
pub struct VerifyDivinedTableRows {
    pub column_type: ColumnType,
    pub alpha_address: BFieldElement,
    pub main_start_address: BFieldElement,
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

    fn is_aux(&self) -> bool {
        matches!(self.column_type, ColumnType::Aux)
    }

    /// The number of absorptions per row.
    fn num_chunks(&self) -> usize {
        if self.is_aux() {
            merkle_leaf_layout(self.row_size()).len().div_ceil(RATE)
        } else {
            MAIN_LEAF_WORDS / RATE
        }
    }
}

/// The secret input that [`VerifyDivinedTableRows`] reads for the given rows,
/// each given as its words: per row, the first chunk of 10 words of the
/// padded leaf, reversed, for `divine 5 divine 5`; the other chunks in order,
/// for the absorbing instruction; and 10 zeros, which the last one divines.
pub fn secret_input_for_rows(
    rows: &[Vec<BFieldElement>],
    column_type: ColumnType,
) -> Vec<BFieldElement> {
    let mut tokens = vec![];
    for row in rows {
        let words = match column_type {
            ColumnType::Main => {
                let mut words = [row.clone(), vec![bfe!(1)]].concat();
                words.resize(MAIN_LEAF_WORDS, bfe!(0));
                words
            }
            _ => [merkle_leaf_words(row), vec![bfe!(1)]].concat(),
        };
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
        let mut parameters = vec![
            (DataType::U32, "num_combination_codeword_checks".to_owned()),
            (DataType::U32, "merkle_tree_height".to_owned()),
            (DataType::VoidPointer, "*merkle_tree_root".to_owned()),
            (DataType::VoidPointer, "*fri_revealed".to_owned()),
            (DataType::VoidPointer, "*table_rows".to_owned()),
        ];
        if self.is_aux() {
            parameters.push((DataType::VoidPointer, "*main_rows".to_owned()));
        }
        parameters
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
        let absorb = if self.is_aux() {
            vec![triton_instr!(x_absorb_horner3); self.num_chunks()]
        } else {
            vec![triton_instr!(b_absorb_horner10); self.num_chunks()]
        };

        // The loop invariant, with `*main_acc` for the auxiliary table only:
        // _ num_leaves *mtr *fri [*main_acc] [α] *rows_end *row [mt_root]
        // `*main_acc` is the address of the last word of the main
        // accumulator of the row's index. `*row` and `*rows_end` are where
        // `recurse_or_return` wants them, and α comes up only for the
        // absorption, so that no word of it is pushed or popped per row.
        let extra = usize::from(self.is_aux());
        let start_accumulator = if self.is_aux() {
            triton_asm!(
                // _ [*main_acc] [α] … [mt_root] *row *rows_end
                pick {10}
                read_mem 3
                addi {MasterMainTable::NUM_COLUMNS + EXTENSION_DEGREE}
                place {13}
            )
        } else {
            triton_asm!(push {self.main_start_address + bfe!(2)} read_mem 3 pop 1)
        };
        let lift_alpha = triton_asm![pick 9; 3];
        let lower_alpha = triton_asm![place 9; 3];

        let loop_label = |h: usize| format!("{entrypoint}_loop_over_rows_height_{h}");
        let loop_over_rows = |h: usize| {
            let loop_over_rows_label = loop_label(h);
            let auth_path = triton_asm![merkle_step; h];
            triton_asm!(
            {loop_over_rows_label}:
                sponge_init
                {&lift_alpha}
                // _ num_leaves *mtr *fri [*main_acc] *rows_end *row [mt_root] [α]
                {&start_accumulator}
                // _ num_leaves *mtr *fri [*main_acc] *rows_end *row [mt_root] [α] [acc]
                divine 5 divine 5
                {&absorb}
                pop 5 pop 5
                pick 11 write_mem 3
                addi {size - EXTENSION_DEGREE}
                place 8
                {&lower_alpha}
                // _ num_leaves *mtr *fri [*main_acc] [α] *rows_end *row_next [mt_root]

                pick {10 + extra}
                read_mem 1
                addi {EXTENSION_DEGREE + 2}
                place {11 + extra}
                dup {13 + extra}
                add
                // _ num_leaves *mtr *fri_next [*main_acc] [α] *rows_end *row_next [mt_root] node_index

                sponge_squeeze
                place 9 place 9 place 9 place 9 place 9
                pop 5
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
                    dup {12 + extra} push {1_u64 << mid} lt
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

        // _ *main_rows → _ *main_acc, the address of the last word of the
        // first main accumulator, stashed below the other arguments
        let stash_main_rows = if self.is_aux() {
            triton_asm!(addi {1 + EXTENSION_DEGREE - 1} place 5)
        } else {
            triton_asm!()
        };
        let unstash_main_rows = if self.is_aux() {
            triton_asm!(pick 5 place 2)
        } else {
            triton_asm!()
        };

        triton_asm!(
            // _ num_combination_codeword_checks merkle_tree_height *merkle_tree_root *fri_revealed *table_rows [*main_rows]
            {entrypoint}:
                {&stash_main_rows}
                swap 1
                addi {1 + EXTENSION_DEGREE}
                swap 1
                read_mem 1
                addi 2
                swap 1
                dup 5
                eq
                assert error_id 41
                // _ [*main_acc] num_checks merkle_tree_height *merkle_tree_root (*fri_revealed_first_elem.0) *table_rows[0]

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
                // _ [*main_acc] num_leaves *merkle_tree_root (*fri_revealed_first_elem.0) *rows_end *table_rows[0]

                {&unstash_main_rows}
                push {self.alpha_address + bfe!(2)} read_mem 3 pop 1
                place 4 place 4 place 4
                // _ num_leaves *mtr *fri [*main_acc] [α] *rows_end *row

                dup {3 + extra + EXTENSION_DEGREE}
                addi {Digest::LEN - 1}
                read_mem {Digest::LEN}
                pop 1

                {&dispatch}
                dup 6 dup 6 eq assert error_id 42
                pop 5
                pop 5
                pop {3 + extra}
                return

            {&nodes}
            {&loops}
        )
    }
}
