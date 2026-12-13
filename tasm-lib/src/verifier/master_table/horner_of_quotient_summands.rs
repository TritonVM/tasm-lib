use triton_vm::prelude::*;
use triton_vm::table::ConstraintType;
use triton_vm::table::master_table::MasterAuxTable;

use crate::array::horner_rows::drop_powers;
use crate::array::horner_rows::push_scratch_and_powers;
use crate::prelude::*;
use crate::verifier::master_table::zerofiers_inverse::ZerofiersInverse;

/// `Σ_i α^i·c_i / Z(i)`, where `c_i` is the value of constraint `i`, `Z(i)`
/// the zerofier of its type, and α, α², α³ are slots 0 to 2 of `*ws`. Replaces
/// dividing out the zerofiers constraint by constraint: the constraints of
/// one type are contiguous, so a Horner chain over all of them, scaled by
/// `Z_t^{-1}·Z_{t'}` at the border from type `t` to the next type `t'`, and by
/// `Z_{initial}^{-1}` at the end, gives the same sum. The zerofier inverses are
/// those [`ZerofiersInverse`] wrote.
///
/// ```text
/// BEFORE: _ *ws *air_evaluation_result
/// AFTER:  _ [value: XFieldElement]
/// ```
#[derive(Debug, Copy, Clone)]
pub struct HornerOfQuotientSummands {
    pub zerofiers_inverse: ZerofiersInverse,
}

impl BasicSnippet for HornerOfQuotientSummands {
    fn parameters(&self) -> Vec<(DataType, String)> {
        vec![
            (DataType::VoidPointer, "*ws".to_owned()),
            (DataType::VoidPointer, "*air_evaluation_result".to_owned()),
        ]
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        vec![(DataType::Xfe, "value".to_owned())]
    }

    fn entrypoint(&self) -> String {
        "tasmlib_verifier_master_table_horner_of_quotient_summands".to_owned()
    }

    fn code(&self, _: &mut Library) -> Vec<LabelledInstruction> {
        let z_inv = |t| self.zerofiers_inverse.zerofier_inv_read_address(t);

        // `_ [α…] [acc] p → _ [α…] [acc·α + c] (p - 3)`, `c` the element at `p`
        let single = triton_asm!(
            read_mem 3
            place 6
            pick 5 pick 5 pick 5
            dup 9 dup 9 dup 9
            xx_mul xx_add
            pick 3
        );
        // `_ [α…] [acc] p → _ [α…] [acc·f] p`, `f` the product of the
        // zerofier inverse of `this` and the inverse of that of `next`
        let scale = |this: ConstraintType, next: Option<ConstraintType>| {
            let factor = match next {
                Some(next) => triton_asm!(
                    push {z_inv(next)} read_mem 3 pop 1 x_invert
                    push {z_inv(this)} read_mem 3 pop 1 xx_mul
                ),
                None => triton_asm!(push {z_inv(this)} read_mem 3 pop 1),
            };
            triton_asm!({&factor} pick 3 place 6 xx_mul pick 3)
        };

        // from the highest constraint index down
        let segments = [
            (
                ConstraintType::Terminal,
                MasterAuxTable::NUM_TERMINAL_CONSTRAINTS,
            ),
            (
                ConstraintType::Transition,
                MasterAuxTable::NUM_TRANSITION_CONSTRAINTS,
            ),
            (
                ConstraintType::Consistency,
                MasterAuxTable::NUM_CONSISTENCY_CONSTRAINTS,
            ),
            (
                ConstraintType::Initial,
                MasterAuxTable::NUM_INITIAL_CONSTRAINTS,
            ),
        ];
        let mut chain = vec![];
        for (i, &(constraint_type, len)) in segments.iter().enumerate() {
            for _ in 0..len % 3 {
                chain.extend(single.clone());
            }
            chain.extend(vec![triton_instr!(x_horner3); len / 3]);
            let next = segments.get(i + 1).map(|&(t, _)| t);
            chain.extend(scale(constraint_type, next));
        }

        triton_asm!(
            {self.entrypoint()}:
                // _ *ws *air
                swap 1
                {&push_scratch_and_powers()}
                // _ *air g g g [α³] [α²] [α]
                pick 12
                addi {3 * MasterAuxTable::NUM_CONSTRAINTS - 1}
                push 0 push 0 push 0 pick 3
                // _ g g g [α³] [α²] [α] [0] p
                {&chain}
                pop 1
                {&drop_powers()}
                return
        )
    }
}
