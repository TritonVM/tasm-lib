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

/// `_ [α³] [α²] [α] [acc] p → _ [α³] [α²] [α] [acc']`: folds in the last `n`
/// base-field coefficients, `p` addressing the highest of them.
fn base_tail(n: usize) -> Vec<LabelledInstruction> {
    let one_step = triton_asm!(
        // _ [α…] [acc] m
        pick 3 pick 3 pick 3
        dup 6 dup 6 dup 6
        xx_mul
        pick 3 add
    );
    match n {
        0 => triton_asm!(pop 1),
        1 => triton_asm!(read_mem 1 pop 1 {&one_step}),
        _ => triton_asm!(
            // _ [α³] [α²] [α] [acc] p
            read_mem 2 pop 1
            // _ [α³] [α²] [α] [acc] m1 m0
            pick 4 pick 4 pick 4
            dup 10 dup 10 dup 10
            xx_mul
            // _ [α³] [α²] [α] m1 m0 [acc·α²]
            dup 7 dup 7 dup 7
            pick 7
            xb_mul
            xx_add
            pick 3 add
        ),
    }
}

/// As [`base_tail`], for extension-field coefficients.
fn ext_tail(n: usize) -> Vec<LabelledInstruction> {
    match n {
        0 => triton_asm!(pop 1),
        1 => triton_asm!(
            read_mem 3 pop 1
            // _ [α…] [acc] [M0]
            pick 5 pick 5 pick 5
            dup 8 dup 8 dup 8
            xx_mul xx_add
        ),
        _ => triton_asm!(
            read_mem 3 read_mem 3 pop 1
            // _ [α…] [acc] [M1] [M0]
            pick 8 pick 8 pick 8
            dup 14 dup 14 dup 14
            xx_mul
            // _ [α…] [M1] [M0] [acc·α²]
            pick 8 pick 8 pick 8
            dup 11 dup 11 dup 11
            xx_mul
            xx_add
            xx_add
        ),
    }
}

/// The number of packed elements of a main row: the extension field elements
/// of 3 consecutive main columns each; see
/// `triton_vm::table::master_table::merkle_leaf_words`.
pub const NUM_PACKED_MAIN: usize = MasterMainTable::NUM_COLUMNS.div_ceil(3);

/// The slot of the weights region that holds α^[`NUM_PACKED_MAIN`]; see
/// [`write_packed_shift`].
pub const PACKED_SHIFT_SLOT: usize = 4;

/// Replacement of `InnerProductOfThreeRowsWithWeights`: the batched value of a
/// main row and an auxiliary row. For a base field main row, as `b_horner3`
/// wants it, `Σ_i main_i·α^i + Σ_j aux_j·α^(NUM_MAIN + j)`. For an extension
/// field main row, the out-of-domain row, with the main columns packed as the
/// Merkle leaves pack them: `Σ_k α^k·(m_3k + x·m_(3k+1) + x²·m_(3k+2)) +
/// α^K·Σ_j aux_j·α^j`, for `K` = [`NUM_PACKED_MAIN`]; this needs α^K in slot
/// [`PACKED_SHIFT_SLOT`] of `*ws`.
///
/// ```text
/// BEFORE: _ *aux *main *ws
/// AFTER:  _ [value: XFieldElement]
/// ```
#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub struct HornerOfTwoRows {
    pub main_is_extension: bool,
}

impl BasicSnippet for HornerOfTwoRows {
    fn parameters(&self) -> Vec<(DataType, String)> {
        let main_type = if self.main_is_extension {
            DataType::Xfe
        } else {
            DataType::Bfe
        };
        let array = |element_type, length| {
            DataType::Array(Box::new(ArrayType {
                element_type,
                length,
            }))
        };
        vec![
            (
                array(DataType::Xfe, MasterAuxTable::NUM_COLUMNS),
                "*aux".to_owned(),
            ),
            (
                array(main_type, MasterMainTable::NUM_COLUMNS),
                "*main".to_owned(),
            ),
            (array(DataType::Xfe, 3), "*ws".to_owned()),
        ]
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        vec![(DataType::Xfe, "value".to_owned())]
    }

    fn entrypoint(&self) -> String {
        let ty = if self.main_is_extension { "xfe" } else { "bfe" };
        format!("tasmlib_array_horner_of_two_rows_{ty}_main")
    }

    fn code(&self, _: &mut Library) -> Vec<LabelledInstruction> {
        const NUM_AUX: usize = MasterAuxTable::NUM_COLUMNS;
        const NUM_MAIN: usize = MasterMainTable::NUM_COLUMNS;

        if self.main_is_extension {
            return self.packed_code();
        }

        let aux_steps = vec![triton_instr!(x_horner3); NUM_AUX / 3];
        let main_steps = if self.main_is_extension {
            vec![triton_instr!(x_horner3); NUM_MAIN / 3]
        } else {
            vec![triton_instr!(b_horner3); NUM_MAIN / 3]
        };
        let main_word_size = if self.main_is_extension { 3 } else { 1 };
        let tail = if self.main_is_extension {
            ext_tail(NUM_MAIN % 3)
        } else {
            base_tail(NUM_MAIN % 3)
        };

        triton_asm!(
            {self.entrypoint()}:
                // _ *aux *main *ws
                pick 1 place 2
                {&push_scratch_and_powers()}
                // _ *main *aux g g g [α³] [α²] [α]
                pick 12
                {&ext_head(NUM_AUX)}
                // _ *main g g g [α³] [α²] [α] [acc] p
                {&aux_steps}
                pop 1
                pick 15 addi {main_word_size * NUM_MAIN - 1}
                {&main_steps}
                // _ [α³] [α²] [α] [acc] p, p addressing the last word of the remaining coefficients
                {&tail}
                {&drop_powers()}
                return
        )
    }
}

impl HornerOfTwoRows {
    fn packed_code(&self) -> Vec<LabelledInstruction> {
        const NUM_AUX: usize = MasterAuxTable::NUM_COLUMNS;
        const NUM_MAIN: usize = MasterMainTable::NUM_COLUMNS;

        let aux_steps = vec![triton_instr!(x_horner3); NUM_AUX / 3];
        let main_steps = vec![triton_instr!(x_horner3); NUM_MAIN / 3];
        // `_ *main → _ [acc] p`: the highest packed element, which has the
        // `NUM_MAIN % 3` last columns, and the address of the last word of
        // the remaining columns
        let last_word = 3 * NUM_MAIN - 1;
        let head = match NUM_MAIN % 3 {
            0 => triton_asm!(addi {last_word} push 0 push 0 push 0 pick 3),
            1 => triton_asm!(addi {last_word} read_mem 3),
            _ => triton_asm!(
                addi {last_word} read_mem 3 place 3
                push 0 push 1 push 0 xx_mul
                pick 3 read_mem 3 place 6
                xx_add pick 3
            ),
        };

        triton_asm!(
            {self.entrypoint()}:
                // _ *aux *main *ws
                dup 2 dup 1
                {&push_scratch_and_powers()}
                pick 12
                {&ext_head(NUM_AUX)}
                {&aux_steps}
                pop 1
                {&drop_powers()}
                // _ *aux *main *ws [Σ_j aux_j·α^j]
                dup 3 addi {3 * PACKED_SHIFT_SLOT + 2} read_mem 3 pop 1 xx_mul
                // _ *aux *main *ws [T]
                pick 4 pick 4
                // _ *aux [T] *main *ws
                push 0 push 0 push 0 pick 3
                addi 2 read_mem 3 pop 1
                push 1 push 0 push 0
                push 0 push 1 push 0
                // _ *aux [T] *main g g g [α] [x²] [x]
                pick 12
                {&head}
                // _ *aux [T] g g g [α] [x²] [x] [acc] p
                {&main_steps}
                pop 1
                {&drop_powers()}
                xx_add
                pick 3 pop 1
                return
        )
    }
}

/// `_ *ws → _ *ws`, with α in slot 0: writes α^[`NUM_PACKED_MAIN`] to slot
/// [`PACKED_SHIFT_SLOT`], by square-and-multiply.
pub fn write_packed_shift() -> Vec<LabelledInstruction> {
    let exponent = NUM_PACKED_MAIN;
    let bits = (0..exponent.ilog2())
        .rev()
        .map(|i| (exponent >> i) & 1 == 1);
    let steps = bits
        .flat_map(|bit| {
            let square = triton_asm!(dup 2 dup 2 dup 2 xx_mul);
            if bit {
                [square, triton_asm!(dup 5 dup 5 dup 5 xx_mul)].concat()
            } else {
                square
            }
        })
        .collect::<Vec<_>>();
    triton_asm!(
        // _ *ws
        dup 0 addi 2 read_mem 3 pop 1
        dup 2 dup 2 dup 2
        // _ *ws [α] [α]
        {&steps}
        // _ *ws [α] [α^K]
        dup 6 addi {3 * PACKED_SHIFT_SLOT} write_mem 3 pop 1
        pop 3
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
        let shift = alpha.mod_pow_u32(NUM_PACKED_MAIN as u32);
        let powers = [alpha, alpha * alpha, alpha * alpha * alpha, xfe!(0), shift];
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
        for main_is_extension in [false, true] {
            const NM: usize = MasterMainTable::NUM_COLUMNS;
            const NA: usize = MasterAuxTable::NUM_COLUMNS;
            let main = (0..NM)
                .map(|i| {
                    xfe!([
                        i as u64 + 3,
                        if main_is_extension { i as u64 } else { 0 },
                        if main_is_extension { 9 } else { 0 }
                    ])
                })
                .collect::<Vec<_>>();
            let aux = (0..NA)
                .map(|i| xfe!([i as u64 + 1, 2, 3 * i as u64]))
                .collect::<Vec<_>>();
            let (ws, mp, ap) = (1000_u64, 5000_u64, 9000_u64);
            let mut ram = HashMap::new();
            alpha_ram(ws, alpha, &mut ram);
            for (j, m) in main.iter().enumerate() {
                if main_is_extension {
                    for (i, c) in m.coefficients.into_iter().enumerate() {
                        ram.insert(bfe!(mp + 3 * j as u64 + i as u64), c);
                    }
                } else {
                    ram.insert(bfe!(mp + j as u64), m.coefficients[0]);
                }
            }
            for (j, a) in aux.iter().enumerate() {
                for (i, c) in a.coefficients.into_iter().enumerate() {
                    ram.insert(bfe!(ap + 3 * j as u64 + i as u64), c);
                }
            }
            let snippet = HornerOfTwoRows { main_is_extension };
            let mut lib = Library::new();
            let code = [
                triton_asm!(push {ap} push {mp} push {ws} call {snippet.entrypoint()} halt),
                snippet.code(&mut lib),
            ]
            .concat();
            let expected = if main_is_extension {
                let x_powers = [xfe!([1, 0, 0]), xfe!([0, 1, 0]), xfe!([0, 0, 1])];
                let packed = (0..NM)
                    .map(|j| main[j] * x_powers[j % 3] * alpha.mod_pow_u32((j / 3) as u32))
                    .sum::<XFieldElement>();
                let shift = alpha.mod_pow_u32(NUM_PACKED_MAIN as u32);
                packed + shift * aux.iter().rev().fold(xfe!(0), |acc, &v| acc * alpha + v)
            } else {
                main.iter()
                    .chain(&aux)
                    .rev()
                    .fold(xfe!(0), |acc, &v| acc * alpha + v)
            };
            assert_eq!(
                expected.coefficients.to_vec(),
                run(code, ram),
                "main ext {main_is_extension}"
            );
        }
    }

    #[test]
    fn packed_shift_is_written() {
        let x = xfe!([7, 11, 13]);
        let ws = 1000_u64;
        let mut ram = HashMap::new();
        for (i, c) in x.coefficients.into_iter().enumerate() {
            ram.insert(bfe!(ws + i as u64), c);
        }
        let code = [
            triton_asm!(push { ws }),
            write_packed_shift(),
            triton_asm!(pop 1 push {ws + 3 * PACKED_SHIFT_SLOT as u64 + 2} read_mem 3 pop 1 halt),
        ]
        .concat();
        let shift = x.mod_pow_u32(NUM_PACKED_MAIN as u32);
        assert_eq!(shift.coefficients.to_vec(), run(code, ram));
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
