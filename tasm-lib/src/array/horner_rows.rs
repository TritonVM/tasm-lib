//! Batching of lists of field elements with the powers of one indeterminate,
//! evaluated with the Horner-step instructions `b_horner3` and `x_horner3`.
//!
//! Element `i` of a batched list has weight α^i, so the batched value is the
//! polynomial whose coefficients are the list, evaluated at α. Horner's rule
//! evaluates it from the highest index down, which is why every chain here
//! starts at the end of its list.
//!
//! The weights region `*ws` holds α, α², α³ in its first three
//! [`XFieldElement`] slots, in that order: the instructions need all three
//! powers on the stack.

use triton_vm::prelude::*;
use triton_vm::table::master_table::MasterAuxTable;
use triton_vm::table::master_table::MasterMainTable;

use triton_vm::stark::MAIN_LEAF_WORDS;
use triton_vm::stark::MAIN_WEIGHT_SHIFT;

use crate::data_type::ArrayType;
use crate::prelude::*;

/// `_ g g g [α³] [α²] [α] [acc] → _ [acc]`, removing the scratch slots `g`
/// into which `x_horner3` writes its last three words.
fn drop_powers() -> Vec<LabelledInstruction> {
    triton_asm!(place 14 place 14 place 14 pop 5 pop 5 pop 2)
}

/// `_ *ws → _ g g g [α³] [α²] [α]`, reading slots 0 to 3 of `*ws` with three
/// instructions. The scratch words `g` come from slot 3, whatever it holds.
fn push_scratch_and_powers() -> Vec<LabelledInstruction> {
    triton_asm!(addi 11 read_mem 5 read_mem 5 read_mem 2 pop 1)
}

/// `_ [α³] [α²] [α] *list → _ [α³] [α²] [α] [acc] p`: starts the Horner chain
/// over the `len` extension-field elements at `*list`, from the highest index.
/// The `len % 3` highest elements are folded in here, so that `p` addresses
/// the last word of an element whose count below it is a multiple of 3.
fn ext_head(len: usize) -> Vec<LabelledInstruction> {
    let last_word = 3 * len - 1;
    match len % 3 {
        0 => triton_asm!(addi {last_word} push 0 push 0 push 0 pick 3),
        1 => triton_asm!(addi {last_word} read_mem 3),
        _ => triton_asm!(
            addi {last_word} read_mem 3
            read_mem 3
            // _ [α…] [acc] [X] p
            place 6
            pick 5 pick 5 pick 5
            dup 9 dup 9 dup 9
            xx_mul xx_add
            pick 3
        ),
    }
}

/// The slot of the weights region that holds α^(S + L - 1), for S =
/// [`MAIN_WEIGHT_SHIFT`] and L = [`MAIN_LEAF_WORDS`], the weight of main
/// column 0; see [`write_leaf_weights`].
pub const MAIN_SHIFT_SLOT: usize = 4;

/// The first of the slots of the weights region that hold β, β² and β³, for
/// β = α⁻¹, followed by a scratch slot; see [`write_leaf_weights`].
pub const INVERSE_POWERS_SLOT: usize = 5;

/// The batched value of an out-of-domain main row and auxiliary row, with the
/// weights of [`batching_weights`]: `Σ_j aux_j·α^j + α^(S + L - 1)·Σ_j
/// main_j·α^-j`, for S = [`MAIN_WEIGHT_SHIFT`] and L = [`MAIN_LEAF_WORDS`].
/// It needs the slots that [`write_leaf_weights`] writes.
///
/// ```text
/// BEFORE: _ *aux *main *ws
/// AFTER:  _ [value: XFieldElement]
/// ```
///
/// [`batching_weights`]: triton_vm::stark::batching_weights
#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub struct HornerOfTwoRows;

impl BasicSnippet for HornerOfTwoRows {
    fn parameters(&self) -> Vec<(DataType, String)> {
        let array = |length| {
            DataType::Array(Box::new(ArrayType {
                element_type: DataType::Xfe,
                length,
            }))
        };
        vec![
            (array(MasterAuxTable::NUM_COLUMNS), "*aux".to_owned()),
            (array(MasterMainTable::NUM_COLUMNS), "*main".to_owned()),
            (array(3), "*ws".to_owned()),
        ]
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        vec![(DataType::Xfe, "value".to_owned())]
    }

    fn entrypoint(&self) -> String {
        "tasmlib_array_horner_of_two_rows".to_owned()
    }

    fn code(&self, _: &mut Library) -> Vec<LabelledInstruction> {
        const NUM_AUX: usize = MasterAuxTable::NUM_COLUMNS;
        const NUM_MAIN: usize = MasterMainTable::NUM_COLUMNS;

        let aux_steps = vec![triton_instr!(x_horner3); NUM_AUX / 3];
        let main_steps = vec![triton_instr!(x_horner3); NUM_MAIN / 3];
        // `_ *ws → _ g g g [β³] [β²] [β]`, like `push_scratch_and_powers`
        let push_scratch_and_inverse_powers = triton_asm!(
            addi {3 * (INVERSE_POWERS_SLOT + 3) + 2} read_mem 5 read_mem 5 read_mem 2 pop 1
        );

        triton_asm!(
            {self.entrypoint()}:
                // _ *aux *main *ws
                dup 1 dup 1
                {&push_scratch_and_inverse_powers}
                pick 12
                {&ext_head(NUM_MAIN)}
                {&main_steps}
                pop 1
                {&drop_powers()}
                // _ *aux *main *ws [Σ_j main_j·β^j]
                dup 3 addi {3 * MAIN_SHIFT_SLOT + 2} read_mem 3 pop 1 xx_mul
                // _ *aux *main *ws [T]
                dup 5 dup 4
                {&push_scratch_and_powers()}
                pick 12
                {&ext_head(NUM_AUX)}
                {&aux_steps}
                pop 1
                {&drop_powers()}
                xx_add
                // _ *aux *main *ws [value]
                pick 3 pop 1 pick 3 pop 1 pick 3 pop 1
                return
        )
    }
}

/// `_ [x] → _ [x^exponent]`, by square-and-multiply.
fn pow_top(exponent: usize) -> Vec<LabelledInstruction> {
    let steps = (0..exponent.ilog2())
        .rev()
        .flat_map(|i| {
            let square = triton_asm!(dup 2 dup 2 dup 2 xx_mul);
            if (exponent >> i) & 1 == 1 {
                [square, triton_asm!(dup 5 dup 5 dup 5 xx_mul)].concat()
            } else {
                square
            }
        })
        .collect::<Vec<_>>();
    triton_asm!(
        dup 2 dup 2 dup 2
        {&steps}
        pick 5 pick 5 pick 5 pop 3
    )
}

/// `_ *ws → _ *ws`, with α in slot 0: writes α^(S + L - 1) to slot
/// [`MAIN_SHIFT_SLOT`], for S = [`MAIN_WEIGHT_SHIFT`] and L =
/// [`MAIN_LEAF_WORDS`]; β, β² and β³, for β = α⁻¹, to the slots from
/// [`INVERSE_POWERS_SLOT`] on; and [`main_accumulator_start`] to
/// `main_start`.
///
/// [`main_accumulator_start`]: triton_vm::stark::main_accumulator_start
pub fn write_leaf_weights(main_start: BFieldElement) -> Vec<LabelledInstruction> {
    let shift = MAIN_WEIGHT_SHIFT + MAIN_LEAF_WORDS - 1;
    let slot = |s: usize| 3 * s;
    triton_asm!(
        // _ *ws
        dup 0 addi 2 read_mem 3 pop 1
        {&pow_top(shift)}
        dup 3 addi {slot(MAIN_SHIFT_SLOT)} write_mem 3 pop 1
        dup 0 addi 2 read_mem 3 pop 1 x_invert
        // _ *ws [β]
        dup 2 dup 2 dup 2 dup 6 addi {slot(INVERSE_POWERS_SLOT)} write_mem 3 pop 1
        dup 2 dup 2 dup 2 dup 2 dup 2 dup 2 xx_mul
        // _ *ws [β] [β²]
        dup 2 dup 2 dup 2 dup 9 addi {slot(INVERSE_POWERS_SLOT + 1)} write_mem 3 pop 1
        xx_mul
        // _ *ws [β³]
        dup 3 addi {slot(INVERSE_POWERS_SLOT + 2)} write_mem 3 pop 1
        dup 0 addi 2 read_mem 3 pop 1 x_invert
        {&pow_top(MasterMainTable::NUM_COLUMNS + 1)}
        push -1 xb_mul
        // _ *ws [−β^(NUM_MAIN + 1)]
        push {main_start} write_mem 3 pop 1
    )
}

/// Replacement of `InnerProductOfXfes`: `Σ_i values_i·α^i`.
///
/// ```text
/// BEFORE: _ *ws *values
/// AFTER:  _ [value: XFieldElement]
/// ```
#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub struct HornerOfXfes {
    pub length: usize,
}

impl BasicSnippet for HornerOfXfes {
    fn parameters(&self) -> Vec<(DataType, String)> {
        let array = |length| {
            DataType::Array(Box::new(ArrayType {
                element_type: DataType::Xfe,
                length,
            }))
        };
        vec![
            (array(3), "*ws".to_owned()),
            (array(self.length), "*values".to_owned()),
        ]
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        vec![(DataType::Xfe, "value".to_owned())]
    }

    fn entrypoint(&self) -> String {
        format!("tasmlib_array_horner_of_{}_xfes", self.length)
    }

    fn code(&self, _: &mut Library) -> Vec<LabelledInstruction> {
        let steps = vec![triton_instr!(x_horner3); self.length / 3];
        triton_asm!(
            {self.entrypoint()}:
                // _ *ws *values
                swap 1
                {&push_scratch_and_powers()}
                // _ *values g g g [α³] [α²] [α]
                pick 12
                {&ext_head(self.length)}
                // _ [α³] [α²] [α] [acc] p
                {&steps}
                pop 1
                {&drop_powers()}
                return
        )
    }
}

/// `_ *ws → _ *ws`, with α in slot 0: writes α² to slot 1 and α³ to slot 2.
pub fn write_alpha_powers() -> Vec<LabelledInstruction> {
    triton_asm!(
        dup 0 addi 2 read_mem 3 pop 1
        dup 2 dup 2 dup 2 dup 2 dup 2 dup 2
        xx_mul
        // _ *ws [α] [α²]
        dup 2 dup 2 dup 2
        pick 8 pick 8 pick 8
        xx_mul
        // _ *ws [α²] [α³]
        dup 6 addi 6 write_mem 3 pop 1
        dup 3 addi 3 write_mem 3 pop 1
    )
}

/// `_ *ws → _ *ws`: writes `x^0, …, x^(count-1)` to the slots starting at
/// `dst`, where `x` is in slot `src`.
pub fn write_powers(src: usize, dst: usize, count: usize) -> Vec<LabelledInstruction> {
    triton_asm!(push 0 push 0 push 1 {&write_powers_times_top(src, dst, count)})
}

/// `_ *ws [c] → _ *ws`: writes `c·x^k` for `k < count` to slots `dst + k`,
/// where `x` is the element in slot `src`.
pub fn write_powers_times_top(src: usize, dst: usize, count: usize) -> Vec<LabelledInstruction> {
    let one_power = |k: usize| {
        triton_asm!(
            // _ *ws [c·x^k]
            dup 2 dup 2 dup 2
            dup 6 addi {3 * (dst + k)} write_mem 3 pop 1
            dup 3 addi {3 * src + 2} read_mem 3 pop 1
            xx_mul
        )
    };
    let all = (0..count).flat_map(one_power).collect::<Vec<_>>();
    triton_asm!({&all} pop 3)
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use triton_vm::stark::batching_weights;
    use twenty_first::math::traits::ModPowU32;

    use super::*;

    fn run(
        code: Vec<LabelledInstruction>,
        ram: HashMap<BFieldElement, BFieldElement>,
    ) -> Vec<BFieldElement> {
        let program = Program::new(&code);
        let nd = NonDeterminism::default().with_ram(ram);
        let mut vm = VMState::new(program, PublicInput::default(), nd);
        vm.run().unwrap();
        (0..3).map(|i| vm.op_stack[i]).collect()
    }

    fn alpha_ram(ws: u64, alpha: XFieldElement, ram: &mut HashMap<BFieldElement, BFieldElement>) {
        let shift = alpha.mod_pow_u32((MAIN_WEIGHT_SHIFT + MAIN_LEAF_WORDS - 1) as u32);
        let beta = alpha.inverse();
        let powers = [
            alpha,
            alpha * alpha,
            alpha * alpha * alpha,
            xfe!(0),
            shift,
            beta,
            beta * beta,
            beta * beta * beta,
        ];
        for (slot, p) in powers.into_iter().enumerate() {
            for (i, c) in p.coefficients.into_iter().enumerate() {
                ram.insert(bfe!(ws + 3 * slot as u64 + i as u64), c);
            }
        }
    }

    fn check_xfes(length: usize) {
        let alpha = xfe!([7, 11, 13]);
        let values = (0..length)
            .map(|i| xfe!([i as u64 + 1, 2 * i as u64 + 5, 3]))
            .collect::<Vec<_>>();
        let (ws, vs) = (1000_u64, 5000_u64);
        let mut ram = HashMap::new();
        alpha_ram(ws, alpha, &mut ram);
        for (j, v) in values.iter().enumerate() {
            for (i, c) in v.coefficients.into_iter().enumerate() {
                ram.insert(bfe!(vs + 3 * j as u64 + i as u64), c);
            }
        }
        let snippet = HornerOfXfes { length };
        let mut lib = Library::new();
        let code = [
            triton_asm!(push {ws} push {vs} call {snippet.entrypoint()} halt),
            snippet.code(&mut lib),
        ]
        .concat();
        let expected = values.iter().rev().fold(xfe!(0), |acc, &v| acc * alpha + v);
        let got = run(code, ram);
        assert_eq!(expected.coefficients.to_vec(), got, "length {length}");
    }

    #[test]
    fn horner_of_xfes() {
        for length in [3, 4, 5, 9, 10, 11] {
            check_xfes(length);
        }
    }

    #[test]
    fn horner_of_two_rows() {
        let alpha = xfe!([7, 11, 13]);
        const NM: usize = MasterMainTable::NUM_COLUMNS;
        const NA: usize = MasterAuxTable::NUM_COLUMNS;
        let main = (0..NM)
            .map(|i| xfe!([i as u64 + 3, i as u64, 9]))
            .collect::<Vec<_>>();
        let aux = (0..NA)
            .map(|i| xfe!([i as u64 + 1, 2, 3 * i as u64]))
            .collect::<Vec<_>>();
        let (ws, mp, ap) = (1000_u64, 5000_u64, 9000_u64);
        let mut ram = HashMap::new();
        alpha_ram(ws, alpha, &mut ram);
        for (p, row) in [(mp, &main), (ap, &aux)] {
            for (j, e) in row.iter().enumerate() {
                for (i, c) in e.coefficients.into_iter().enumerate() {
                    ram.insert(bfe!(p + 3 * j as u64 + i as u64), c);
                }
            }
        }
        let snippet = HornerOfTwoRows;
        let mut lib = Library::new();
        let code = [
            triton_asm!(push {ap} push {mp} push {ws} call {snippet.entrypoint()} halt),
            snippet.code(&mut lib),
        ]
        .concat();
        let (aux_weights, main_weights) = batching_weights(alpha);
        let expected = main
            .iter()
            .zip(&main_weights)
            .chain(aux.iter().zip(&aux_weights))
            .map(|(&v, &w)| v * w)
            .sum::<XFieldElement>();
        assert_eq!(expected.coefficients.to_vec(), run(code, ram));
    }

    #[test]
    fn leaf_weights_are_written() {
        let x = xfe!([7, 11, 13]);
        let (ws, start) = (1000_u64, 3000_u64);
        let mut ram = HashMap::new();
        for (i, c) in x.coefficients.into_iter().enumerate() {
            ram.insert(bfe!(ws + i as u64), c);
        }
        let read = |a: u64| triton_asm!(push {a + 2} read_mem 3 pop 1);
        let code = [
            triton_asm!(push { ws }),
            write_leaf_weights(bfe!(start)),
            triton_asm!(pop 1),
            read(ws + 3 * MAIN_SHIFT_SLOT as u64),
            read(ws + 3 * INVERSE_POWERS_SLOT as u64 + 6),
            read(start),
            triton_asm!(halt),
        ]
        .concat();
        let program = Program::new(&code);
        let mut vm = VMState::new(
            program,
            PublicInput::default(),
            NonDeterminism::default().with_ram(ram),
        );
        vm.run().unwrap();
        let top = |o: usize| xfe!([vm.op_stack[o], vm.op_stack[o + 1], vm.op_stack[o + 2]]);
        let shift = x.mod_pow_u32((MAIN_WEIGHT_SHIFT + MAIN_LEAF_WORDS - 1) as u32);
        assert_eq!(triton_vm::stark::main_accumulator_start(x), top(0));
        assert_eq!(x.inverse() * x.inverse() * x.inverse(), top(3));
        assert_eq!(shift, top(6));
    }

    #[test]
    fn powers_are_written() {
        let x = xfe!([7, 11, 13]);
        let ws = 1000_u64;
        let mut ram = HashMap::new();
        for (i, c) in x.coefficients.into_iter().enumerate() {
            ram.insert(bfe!(ws + i as u64), c);
            ram.insert(bfe!(ws + 3 + i as u64), c);
        }
        let code = [
            triton_asm!(push {ws}),
            write_powers(1, 10, 4),
            write_alpha_powers(),
            triton_asm!(pop 1 push {ws + 10 * 3 + 3 * 3 + 2} read_mem 3 pop 1 push {ws + 8} read_mem 3 pop 1 halt),
        ]
        .concat();
        let program = Program::new(&code);
        let mut vm = VMState::new(
            program,
            PublicInput::default(),
            NonDeterminism::default().with_ram(ram),
        );
        vm.run().unwrap();
        let top = |o: usize| xfe!([vm.op_stack[o], vm.op_stack[o + 1], vm.op_stack[o + 2]]);
        assert_eq!(x * x * x, top(0), "alpha^3");
        assert_eq!(x * x * x, top(3), "x^3 written to slot 13");
    }
}

#[cfg(test)]
mod step_tests {
    use std::collections::HashMap;

    use super::*;

    #[test]
    fn b_horner3_alone() {
        let alpha = xfe!([7, 11, 13]);
        let mut ram = HashMap::new();
        for (a, v) in [(100_u64, 5_u64), (99, 6), (98, 8)] {
            ram.insert(bfe!(a), bfe!(v));
        }
        let mut code = vec![];
        for p in [alpha * alpha * alpha, alpha * alpha, alpha] {
            let [c0, c1, c2] = p.coefficients;
            code.extend(triton_asm!(push {c2} push {c1} push {c0}));
        }
        code.extend(triton_asm!(push 0 push 0 push 1 push 100 b_horner3 halt));
        let mut vm = VMState::new(
            Program::new(&code),
            PublicInput::default(),
            NonDeterminism::default().with_ram(ram),
        );
        vm.run().unwrap();
        let got = xfe!([vm.op_stack[1], vm.op_stack[2], vm.op_stack[3]]);
        let expected =
            xfe!(1) * alpha * alpha * alpha + xfe!(5) * alpha * alpha + xfe!(6) * alpha + xfe!(8);
        assert_eq!(expected, got);
        assert_eq!(bfe!(97), vm.op_stack[0]);
    }
}
