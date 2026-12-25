//! A PLONK proof of the AIR relations of the two inner proofs of the
//! two-to-one verifier, with the copies of the circuit side by side
//! (`specs/plonk-air-evaluation.md` in triton-autoresearch).
//!
//! [`air_inputs`] defines the input of one AIR relation, which a
//! [`StarkVerify`](super::stark_verify::StarkVerify) that defers the AIR
//! writes to memory, and computes it from a claim and a proof in Rust.
//! [`checks`] is the part of the verifier that checks the PLONK proof.

pub mod air_inputs;
pub mod checks;
pub mod prover;
