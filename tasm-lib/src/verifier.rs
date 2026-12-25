#![doc = include_str!("verifier/agreement.md")]

pub mod challenges;
pub mod claim;
pub mod eval_arg;
pub mod fri;
pub mod master_table;
pub mod obligations;
pub mod out_of_domain_points;
pub mod own_program_digest;
pub mod plonk_checks;
pub mod read_and_verify_own_program_digest_from_std_in;
pub mod sample_outside_base_field;
pub mod stark_verify;
pub mod stir;
pub mod vm_proof_iter;
pub mod xfe_ntt;
