use triton_vm::prelude::*;

use crate::arithmetic::xfe::mod_pow_u32::XfeModPowU32;
use crate::prelude::*;

/// The terminal of an evaluation argument over the `len` symbols that start
/// at `*first`. Unlike [`ComputeTerminalDynSizedDynamicSymbols`](super::compute_terminal_dyn_sized_dynamic_symbols::ComputeTerminalDynSizedDynamicSymbols), the symbols
/// need not be a list: the obligation stream of a claim, for example, is its
/// field `obligations` without the field size and the list length.
///
/// ```text
/// BEFORE: _ [challenge: XFieldElement] [initial: XFieldElement] *first len
/// AFTER:  _ [terminal: XFieldElement]
/// ```
#[derive(Debug, Default, Copy, Clone, Eq, PartialEq, Hash)]
pub struct ComputeTerminalDynSizedDynamicSlice;

impl BasicSnippet for ComputeTerminalDynSizedDynamicSlice {
    fn parameters(&self) -> Vec<(DataType, String)> {
        vec![
            (DataType::Xfe, "challenge".to_owned()),
            (DataType::Xfe, "initial".to_owned()),
            (DataType::VoidPointer, "*first".to_owned()),
            (DataType::U32, "len".to_owned()),
        ]
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        vec![(DataType::Xfe, "terminal".to_owned())]
    }

    fn entrypoint(&self) -> String {
        "tasmlib_verifier_eval_arg_compute_terminal_dyn_sized_dynamic_slice".into()
    }

    fn code(&self, library: &mut Library) -> Vec<LabelledInstruction> {
        // terminal = α^len·(initial + β·Σ_i s_i·β^i) for β = 1/α, by Horner's
        // rule at β over the symbols from the last: `b_horner3` reads three
        // symbols from the highest address down. Twelve at a time, then three
        // at a time, then one at a time.
        let entrypoint = self.entrypoint();
        let pow = library.import(Box::new(XfeModPowU32));
        let blocks = format!("{entrypoint}_blocks");
        let threes = format!("{entrypoint}_threes");
        let singles = format!("{entrypoint}_singles");
        let general = format!("{entrypoint}_general");
        let zero = format!("{entrypoint}_zero");

        triton_asm!(
            {entrypoint}:
                // _ [α] [initial] *first len; α = 0 has no inverse
                dup 7 dup 7 dup 7
                push 0 eq swap 1 push 0 eq mul swap 1 push 0 eq mul
                push 1 swap 1
                skiz call {zero}
                skiz call {general}
                return

            // the terminal for α = 0: the last symbol, or initial if there is none
            {zero}:
                pop 1
                dup 0 push 0 eq
                pick 2 pick 2 add addi -1 read_mem 1 pop 1
                // _ [α] [initial] e s, e = [len = 0]
                push 1 dup 2 push -1 mul add mul
                place 4
                xb_mul
                pick 3 add
                pick 3 pop 1 pick 3 pop 1 pick 3 pop 1
                push 0
                return

            {general}:
                push 12 dup 1 div_mod swap 1 pop 1
                dup 2 add addi -1
                // _ [α] [initial] *first len end12
                dup 8 dup 8 dup 8 x_invert
                dup 2 dup 2 dup 2 dup 2 dup 2 dup 2 xx_mul
                dup 5 dup 5 dup 5 xx_mul
                pick 5 pick 5 pick 5
                dup 2 dup 2 dup 2 dup 2 dup 2 dup 2 xx_mul
                pick 5 pick 5 pick 5
                push 0 push 0 push 0
                dup 14 dup 14 add addi -1
                // _ [α] [initial] *first len end [β³] [β²] [β] [acc] ptr
                call {blocks}
                // end3 = end12 - 3·⌊(len mod 12)/3⌋
                push 12 dup 15 div_mod swap 1 pop 1
                push 3 swap 1 div_mod pop 1
                push -3 mul dup 1 add
                swap 14 pop 1
                call {threes}
                // end1 = end3 - len mod 3 = *first - 1
                push 3 dup 15 div_mod swap 1 pop 1
                push -1 mul dup 1 add
                swap 14 pop 1
                call {singles}
                pop 1
                // _ [α] [initial] *first len end [β³] [β²] [β] [R]
                dup 5 dup 5 dup 5 xx_mul
                place 12 place 12 place 12
                pop 5 pop 5
                // _ [α] [initial] *first len [β·R]
                pick 4 pop 1
                pick 6 pick 6 pick 6 xx_add
                // _ [α] len [initial + β·R]
                pick 6 pick 6 pick 6
                pick 6 place 3
                call {pow}
                xx_mul
                return

            {blocks}:
                dup 0 dup 14 eq skiz return
                b_horner3 b_horner3 b_horner3 b_horner3
                recurse

            {threes}:
                dup 0 dup 14 eq skiz return
                b_horner3
                recurse

            // _ end [β³] [β²] [β] [acc] ptr → _ end [β³] [β²] [β] [acc·β + s] (ptr - 1)
            {singles}:
                dup 0 dup 14 eq skiz return
                read_mem 1
                place 4
                pick 3 pick 3 pick 3
                dup 7 dup 7 dup 7 xx_mul
                pick 3 add
                pick 3
                recurse
        )
    }
}

#[cfg(test)]
mod tests {
    use triton_vm::air::cross_table_argument::CrossTableArg;
    use triton_vm::air::cross_table_argument::EvalArg;

    use super::*;
    use crate::test_prelude::*;

    impl Function for ComputeTerminalDynSizedDynamicSlice {
        fn rust_shadow(
            &self,
            stack: &mut Vec<BFieldElement>,
            memory: &mut HashMap<BFieldElement, BFieldElement>,
        ) -> Result<(), RustShadowError> {
            let len = stack.pop().ok_or(RustShadowError::StackUnderflow)?.value();
            let first = stack.pop().ok_or(RustShadowError::StackUnderflow)?;
            let mut pop_xfe = || -> Result<XFieldElement, RustShadowError> {
                Ok(XFieldElement::new([
                    stack.pop().ok_or(RustShadowError::StackUnderflow)?,
                    stack.pop().ok_or(RustShadowError::StackUnderflow)?,
                    stack.pop().ok_or(RustShadowError::StackUnderflow)?,
                ]))
            };
            let initial = pop_xfe()?;
            let challenge = pop_xfe()?;
            let symbols = (0..len)
                .map(|i| memory.get(&(first + bfe!(i))).copied().unwrap_or_default())
                .collect_vec();
            let terminal = EvalArg::compute_terminal(&symbols, initial, challenge);
            stack.extend(terminal.coefficients.into_iter().rev());
            Ok(())
        }

        fn pseudorandom_initial_state(
            &self,
            seed: [u8; 32],
            bench_case: Option<BenchmarkCase>,
        ) -> FunctionInitialState {
            let mut rng = StdRng::from_seed(seed);
            let len = match bench_case {
                Some(BenchmarkCase::CommonCase) => 30,
                Some(BenchmarkCase::WorstCase) => 100,
                None => rng.random_range(0..100),
            };
            let first: BFieldElement = rng.random();
            let initial: XFieldElement = rng.random();
            let challenge: XFieldElement = rng.random();
            let memory = (0..len).map(|i| (first + bfe!(i), rng.random())).collect();
            let stack = [
                self.init_stack_for_isolated_run(),
                challenge.coefficients.into_iter().rev().collect(),
                initial.coefficients.into_iter().rev().collect(),
                vec![first, bfe!(len)],
            ]
            .concat();
            FunctionInitialState { stack, memory }
        }
    }

    #[macro_rules_attr::apply(test)]
    fn rust_shadow() {
        ShadowedFunction::new(ComputeTerminalDynSizedDynamicSlice).test();
    }
}
