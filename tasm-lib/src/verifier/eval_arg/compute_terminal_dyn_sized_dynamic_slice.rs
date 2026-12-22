use triton_vm::prelude::*;

use crate::prelude::*;
use crate::verifier::eval_arg::compute_terminal_dyn_sized_dynamic_symbols::ComputeTerminalDynSizedDynamicSymbols;

/// The terminal of an evaluation argument over the `len` symbols that start
/// at `*first`. Unlike [`ComputeTerminalDynSizedDynamicSymbols`], the symbols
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
        // ponytail: reuses the loop of the list variant through its label;
        // give the loop a snippet of its own if a third caller appears
        let list_variant = library.import(Box::new(ComputeTerminalDynSizedDynamicSymbols));
        let loop_label = format!("{list_variant}_loop");

        triton_asm!(
            {self.entrypoint()}:
                // _ [challenge] [initial] *first len
                dup 1
                add
                // _ [challenge] [initial] *first (*last + 1)
                place 4
                place 4
                // _ [challenge] *first (*last + 1) [initial]

                call {loop_label}
                // _ [challenge] (*last + 1) (*last + 1) [acc]

                swap 5
                pop 1
                swap 5
                pop 1
                swap 5
                pop 1
                pop 2
                // _ [acc]

                return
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
