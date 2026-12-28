//! Challenges sampled outside the base field, which contains every domain, as
//! `ProofStream::sample_scalars_until` samples them in triton-vm: the verifier
//! squeezes again until the condition holds. Then no division by the distance
//! of such a challenge from a domain point fails.

use itertools::Itertools;
use triton_vm::prelude::*;

use crate::hashing::algebraic_hasher::sample_scalar_one::SampleScalarOne;
use crate::hashing::algebraic_hasher::sample_scalars::SampleScalars;
use crate::prelude::*;

/// `_ [x] → _ b`, with b = 1 if x lies outside the base field, 0 otherwise.
fn outside_base_field() -> Vec<LabelledInstruction> {
    triton_asm!(pop 1 push 0 eq swap 1 push 0 eq mul push 0 eq)
}

/// One scalar `x`, sampled again until `x^(2^log2_power)` lies outside the
/// base field, which implies that `x` does.
#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub struct SampleScalarOutsideBaseField {
    pub log2_power: u32,
}

impl BasicSnippet for SampleScalarOutsideBaseField {
    fn parameters(&self) -> Vec<(DataType, String)> {
        vec![]
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        vec![(DataType::Xfe, "scalar".to_owned())]
    }

    fn entrypoint(&self) -> String {
        format!(
            "tasmlib_verifier_sample_scalar_outside_base_field_{}",
            self.log2_power
        )
    }

    fn code(&self, library: &mut Library) -> Vec<LabelledInstruction> {
        let entrypoint = self.entrypoint();
        let sample_scalar_one = library.import(Box::new(SampleScalarOne));
        let square = (0..self.log2_power)
            .flat_map(|_| triton_asm!(dup 2 dup 2 dup 2 xx_mul))
            .collect_vec();
        triton_asm!(
            // _ → _ [x]
            {entrypoint}:
                call {sample_scalar_one}
                dup 2 dup 2 dup 2 {&square}
                {&outside_base_field()}
                skiz return
                pop 3
                recurse
        )
    }
}

/// `n` distinct points outside the base field, as a list: `_ n → _ *list`.
#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub struct SamplePointsOutsideBaseField;

impl BasicSnippet for SamplePointsOutsideBaseField {
    fn parameters(&self) -> Vec<(DataType, String)> {
        vec![(DataType::U32, "num_points".to_owned())]
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        vec![(
            DataType::List(Box::new(DataType::Xfe)),
            "*points".to_owned(),
        )]
    }

    fn entrypoint(&self) -> String {
        "tasmlib_verifier_sample_points_outside_base_field".to_owned()
    }

    fn code(&self, library: &mut Library) -> Vec<LabelledInstruction> {
        let entrypoint = self.entrypoint();
        let sample_scalars = library.import(Box::new(SampleScalars));
        let attempt = format!("{entrypoint}_attempt");
        let outer = format!("{entrypoint}_outer");
        let inner = format!("{entrypoint}_inner");
        let xfe_eq = triton_asm!(pick 3 eq place 4 pick 2 eq place 3 eq mul mul);
        triton_asm!(
            // _ n → _ *list
            {entrypoint}:
                push 0
                call {attempt}
                pick 1 pop 1
                return

            // _ n *old → _ n *list
            {attempt}:
                pop 1
                dup 0 call {sample_scalars}
                // valid: every point outside the base field, and no two equal
                push 1 dup 1 addi 1 dup 3
                call {outer}
                pop 2
                skiz return
                recurse

            // _ *list b *x k → _ *list b' *x_end 0, for the k points from *x
            {outer}:
                dup 0 push 0 eq skiz return
                dup 1 addi 2 read_mem 3 pop 1
                {&outside_base_field()}
                pick 3 mul place 2
                // compare with the k - 1 points after it
                dup 1 addi 3 dup 1 addi -1
                call {inner}
                pop 2
                addi -1 swap 1 addi 3 swap 1
                recurse

            // _ b *x k' *y j → _ b' *x k' *y_end 0
            {inner}:
                dup 0 push 0 eq skiz return
                dup 1 addi 2 read_mem 3 pop 1
                dup 6 addi 2 read_mem 3 pop 1
                {&xfe_eq}
                push 0 eq pick 5 mul place 4
                addi -1 swap 1 addi 3 swap 1
                recurse
        )
    }
}

#[cfg(test)]
mod tests {
    use std::collections::HashMap;

    use super::*;
    use crate::empty_stack;
    use crate::test_prelude::test;

    /// Whether the check of [`SamplePointsOutsideBaseField`] accepts `points`.
    fn accepts(points: &[XFieldElement]) -> bool {
        let snippet = SamplePointsOutsideBaseField;
        let mut library = Library::new();
        library.import(Box::new(snippet));
        let list = bfe!(1_u64 << 32);
        let outer = format!("{}_outer", snippet.entrypoint());
        let code = triton_asm!(
            push {list} push 1 push {list + bfe!(1)} push {points.len()}
            call {outer} pop 2
            halt
            {&library.all_imports()}
        );
        let ram: HashMap<_, _> = points
            .iter()
            .flat_map(|x| x.coefficients)
            .enumerate()
            .map(|(i, c)| (list + bfe!(1 + i as u64), c))
            .collect();
        let mut vm_state = VMState::new(
            Program::new(&code),
            PublicInput::default(),
            NonDeterminism::default().with_ram(ram),
        );
        vm_state.op_stack.stack = empty_stack();
        vm_state.run().unwrap();
        vm_state.op_stack.stack.last() == Some(&bfe!(1))
    }

    #[macro_rules_attr::apply(test)]
    fn points_must_be_distinct_and_outside_the_base_field() {
        let [a, b, c] = [xfe!([3, 1, 4]), xfe!([1, 0, 5]), xfe!([9, 2, 0])];
        assert!(accepts(&[]));
        assert!(accepts(&[a, b, c]));
        assert!(!accepts(&[a, xfe!(7), c]));
        assert!(!accepts(&[a, b, a]));
        assert!(!accepts(&[a, b, b]));
    }
}
