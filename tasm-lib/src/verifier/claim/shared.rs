use crate::data_type::DataType;
use crate::data_type::StructType;

// TODO: This *must* match the type of `Claim` used in Triton VM. It would be preferable if
// it could be derived/generated from that type at the source.
// The tests below *should* verify that this type is consistent with the one used in TVM.
pub(crate) fn claim_type() -> StructType {
    StructType {
        name: "Claim".to_owned(),
        fields: vec![
            ("program_digest".to_owned(), DataType::Digest),
            ("version".to_owned(), DataType::U32),
            ("input".to_owned(), DataType::List(Box::new(DataType::Bfe))),
            ("output".to_owned(), DataType::List(Box::new(DataType::Bfe))),
            (
                "obligations".to_owned(),
                DataType::List(Box::new(DataType::StructRef(obligation_type()))),
            ),
        ],
    }
}

/// The type of an evaluation obligation; it *must* match
/// `triton_vm::obligation::Obligation`.
pub(crate) fn obligation_type() -> StructType {
    StructType {
        name: "Obligation".to_owned(),
        fields: vec![
            ("root".to_owned(), DataType::Digest),
            ("domain_offset".to_owned(), DataType::Bfe),
            ("log2_domain_length".to_owned(), DataType::U32),
            ("degree_bound".to_owned(), DataType::U32),
            (
                "evaluations".to_owned(),
                DataType::List(Box::new(DataType::Tuple(vec![
                    DataType::Xfe,
                    DataType::Xfe,
                ]))),
            ),
        ],
    }
}

#[cfg(test)]
use triton_vm::prelude::*;

/// Insert a claim into static memory, assuming static memory is empty prior to this insertion.
/// Returns the pointer to the inserted claim, and the size of the encoded claim.
#[cfg(test)]
pub(crate) fn insert_claim_into_static_memory(
    memory: &mut std::collections::HashMap<BFieldElement, BFieldElement>,
    claim: &Claim,
) -> (BFieldElement, u32) {
    // Statically allocated memory starts at -2 and grows downward. So a value of size 1
    // will be assigned to address `-2` if no other static memory allocations have occurred
    // before it.

    let size_of_encoded_claim: u32 = claim.encode().len().try_into().unwrap();
    let size_as_i32: i32 = size_of_encoded_claim.try_into().unwrap();
    let claim_pointer = bfe!(-size_as_i32 - 1);

    crate::memory::encode_to_memory(memory, claim_pointer, claim);

    (claim_pointer, size_of_encoded_claim)
}
