# Agreement of the Rust Verifier and the tasm Verifier

This module proves that two verifiers agree:

- the tasm verifier
  [`StarkVerify`](crate::verifier::stark_verify::StarkVerify), and
- the Rust verifier `triton_vm::stark::Verifier::verify`, from the branch
  `univariate-relativity` of `triton-vm`, which tasm-lib's `Cargo.toml`
  patches in, for a `Stark` whose `ldt_choice` is `None` or `Some(LdtChoice::Stir)`.

The low-degree test is STIR: with `ldt_choice` `None`, `Stark::ldt` uses
STIR. The tasm verifier does not verify FRI proofs: `DeriveStirFromStark` and
`stir_verify_for` panic at compile time if `ldt_choice` is
`Some(LdtChoice::Fri)`. `stir_verify_for` picks `StirVerify::<k>` for the
folding factor k of the `Stark`, one of 4, 8, 16 and 32; it panics on any
other.

Agreement is defined in section *Agreement of the Verifiers* of the
autoresearch ground rules (`AUTORESEARCH.md`, §1, in the repository
`triton-autoresearch`). Section [Definitions](#definitions) below restates it.

Rounds and notation are those of section *The Interactive Oracle Proof* of the
chapter
[Soundness](https://github.com/TritonVM/triton-vm/blob/master/specification/src/soundness.md).
The checks are those of its section *Verifier Checks*, with the rows of FRI
replaced by the rows of section *Verifier Checks* of the chapter [STIR
Soundness](https://github.com/TritonVM/triton-vm/blob/master/specification/src/stir-soundness.md).
Notation for STIR is that of the latter chapter. Neither section is on `master`
yet.

## What It Means for This Document to Hold

This document *holds* for a version of the code if the following four
conditions are true of that version.

1. **Each row is true.** Each row of section [The Checks](#the-checks) says:
   whenever the Rust check fails, the tasm instructions fail, and whenever it
   passes, they pass. The table in section [Transcript](#transcript) says the
   two verifiers absorb and squeeze the same values in the same order. Each row
   of section [Inputs](#inputs-from-nondeterminism) says the named check binds
   the value. Each of these is true of the code, including the error IDs and
   the order of operations.
2. **The lists are complete.** Section [The Checks](#the-checks) has a row for
   every way the Rust verifier can reject: every row and item of section
   *Verifier Checks*, and every panic. Section
   [Inputs](#inputs-from-nondeterminism) has a row for every value V₁ reads
   that the prover controls, the proof hints included. A check or value missing
   from these lists is a gap that the argument does not mention.
3. **The argument is valid.** Given 1 and 2, section
   [Proof of Agreement](#proof-of-agreement) derives the two clauses of
   section [Definitions](#definitions).
4. **The open items are the only failures.** Every place where a clause fails
   is listed in section [Open Items](#open-items).

If the document holds, then V₁ accepts a false claim with at most the
probability that the chapter Soundness bounds for the Rust verifier, plus the
probability of a collision of Tip5, plus the error ε_ND of the checks of
section [Inputs](#inputs-from-nondeterminism) that hold only with high
probability, except where an open item says otherwise.

This is why the document matters. The chapter bounds the soundness error of
the Rust verifier only. Recursion accepts proofs through the tasm verifier.
If V₁ accepts a proof that the Rust verifier rejects, the chapter's bound does
not apply to V₁. If V₁ rejects a proof that the Rust verifier accepts, no
false claim is accepted, but a valid proof cannot be verified recursively.

The tests check condition 1 only on honest proofs (section
[Transcript](#transcript)). For proofs that are not honest, conditions 1 to 4
rest on reading the argument, and on the tests in `stir.rs` that change one
item of an honest proof, or one word of the proof hints, and expect both
verifiers, or V₁, to reject. At present, condition 2 is not established for
the cells of `ram` outside the two encodings and the proof hints (item 4).
No other clause is known to fail.

## When to Update This Document

A change to either verifier updates this document in the same pull request,
and so does a change to section *Verifier Checks* of the chapter. What to
update:

- A check is added, removed, reordered, or changes its error ID: the row of
  that check in section [The Checks](#the-checks).
- A proof item is added or removed, or a squeeze moves: the table in section
  [Transcript](#transcript). The sponge test in `stark_verify.rs` fails until
  `StarkVerify::replay_rust_verifier_transcript` is changed the same way.
- The number or order of the digests read from `NonDeterminism`, or the
  layout of the proof hints, changes: section
  [Inputs](#inputs-from-nondeterminism).
- The tasm verifier reads a new value from `NonDeterminism` or from the proof
  hints: a row in that table, naming the check that binds the value. A value
  that no check binds makes the change unsound.
- The rows of either section *Verifier Checks*, or of the chapter Obligation
  Soundness, change: the numbering C1 to C20, S1 to S8, O1 to O5 and P6 to
  P7.

A reviewer of such a change reads the rows it touches and checks that they
still hold. Section [Open Items](#open-items) lists where agreement does not
hold yet. Closing an item removes it.

## Notation

- N is the padded height.
- H = ⟨g⟩ is the trace domain, and g its generator.
- D = L₀ = o · ⟨ω⟩ is the initial STIR domain, with offset o and generator ω.
- M is the number of full rounds of STIR. Full round i, for 1 ≤ i ≤ M, reads
  the word vᵢ₋₁ on Lᵢ₋₁ at t_{i−1} queries, and samples sᵢ out-of-domain
  points. The final round reads v_M at t_M queries. The folding factor is 𝗄,
  the same in every round; it is 8 for the default parameters.
- A query of round i is an index into Lᵢ₋₁. Its *folded index* is the index
  modulo |Lᵢ₋₁| / 𝗄. A leaf of the tree of vᵢ₋₁ holds the 𝗄 values of vᵢ₋₁
  at the points w with the same power w^𝗄; the folded index is its index.
  The *root* of the leaf with folded index f is x = oᵢ · ωᵢ^f, with oᵢ and ωᵢ
  the offset and generator of Lᵢ₋₁. Its points are x · ω'ʲ, 0 ≤ j < 𝗄, with
  ω' = ωᵢ^(|Lᵢ₋₁|/𝗄) of order 𝗄.
- Gᵢ is the quotient set of round i: the distinct points x^𝗄 of the queries,
  then the out-of-domain points not among them, and nᵢ = |Gᵢ|. 𝖠𝗇𝗌ᵢ is the
  map from Gᵢ to the answers, as in the chapter STIR Soundness. Aᵢ is the
  interpolant of 𝖠𝗇𝗌ᵢ on Gᵢ, and Zᵢ = ∏(X − p) over p ∈ Gᵢ.
- Wᵢ is the set of the points of the leaves that round i + 1 reveals, for
  1 ≤ i ≤ M. G is the set of the distinct points x^𝗄 of the final queries,
  and P the final polynomial.
- 𝔼 is the extension field, with |𝔼| = p³.
- y is the codeword that the verifier computes from the opened rows of the
  tables, at the queried points (C16).
- 𝛘 are the table-linking challenges and α is the out-of-domain point. The
  batching weights are the powers of single field elements: κ for the AIR
  constraints, so constraint j has weight κʲ, and μ, ν, γ for the DEEP
  quotients, so trace column i has weight μⁱ, randomized segment i has weight
  νⁱ, and DEEP word j has weight γʲ. The chapter
  [Soundness](https://github.com/TritonVM/triton-vm/blob/master/specification/src/soundness.md)
  defines them in rounds 2 and 4.
- k = 4, the number of segments of the quotient, not to be confused with the
  folding factor 𝗄. The quotient is split into the k + 1 segments s₀, …, s_k.
  The prover claims the values σᵢ for sᵢ(αᵏ), 0 ≤ i < k, and τᵢ for sᵢ((ζα)ᵏ),
  1 ≤ i ≤ k, where ζ is a fixed constant.
- qⱼ(α) is the value of the j-th constraint at α, computed from the
  out-of-domain rows.

## Definitions

A *claim* c is a Rust value of type `Claim`. A *proof* π is a Rust value of
type `Proof`.

The *single verifier* V₁ is a Triton VM program. It reads the `BFieldCodec`
encodings of c and π from memory, calls `StarkVerify` on them and on an
address in page 0 (the addresses below 2³²) of the *proof hints*, and halts.
The proof hints are words of memory that `StarkVerify` reads in place of
values it would otherwise compute (section
[Inputs](#inputs-from-nondeterminism)).

R(c, π) holds if `Verifier::verify(c, π)` returns `Ok(())`. If the Rust
verifier panics, R(c, π) does not hold.

Two proofs π and π' are *equivalent*, written π ≃ π', if they differ at most
in these places:

- the payloads of their `AuthenticationStructure` items, and
- the field `auth_structure` of their `StirResponse` items.

The tasm verifier reads the lengths of these fields, but none of their digests.
It reads the authentication paths from `NonDeterminism` instead (section
[Inputs](#inputs-from-nondeterminism)). So agreement is stated up to
equivalence:

1. **Completeness.** If R(c, π) holds, then V₁ halts on (c, π), with the
   digests that `StarkVerify::update_nondeterminism` supplies, and with the
   proof hints of `StarkVerify::proof_hints`, written with
   `ProofHints::write_to_memory` to page 0 where they overlap neither
   encoding.
2. **Soundness.** Suppose V₁ halts on (c, π), with any value of
   `NonDeterminism`. Then R(c, π') holds for some π' ≃ π, unless the prover
   has found a collision of Tip5, or a sponge state from which the point γ of
   section [Inputs](#inputs-from-nondeterminism) makes a check pass on a
   false identity.

Equivalence is needed: take a proof that both verifiers accept, and change one
digest of an `AuthenticationStructure` item. The Rust verifier now rejects. V₁
still halts with the same nondeterminism, because it never reads that digest.
So clause 2 of the ground rules asks only for some proof π' that the Rust
verifier accepts, computable from π and the nondeterminism. Here π' is the
proof that section [Inputs](#inputs-from-nondeterminism) builds from the
accepted paths.

## Inputs from `NonDeterminism`

A value that V₁ reads is *bound* if changing it either changes a challenge or
makes a check fail, except with the probability ε_ND below. V₁ reads these
values that the prover controls. The table names what binds each.

| Value | Where | Bound by |
| :--- | :--- | :--- |
| The encoding of c | `ram` | The transcript, which absorbs c first (section [Transcript](#transcript)). |
| The encoding of π | `ram` | Items that the transcript absorbs: the transcript. Table rows: the Merkle roots of the tables, by C15. STIR leaves: the STIR roots, by S5. Rows of obligations and of the words g (`ObligationValues`): the roots of the obligations and of the words g, by O4. Authentication structures: only their lengths are read (692 in a `StirResponse`, `eq assert` in `DequeueNextAs` otherwise), and they are not bound. |
| The authentication paths | `digests` | The comparison of the computed root with the committed root: `assert_vector` with error 693 in `merkle_leaf_loop` of `StirVerify`, for S5; `assert_vector` with error 40 in `VerifyTableRows`, for C15; `assert_vector` with error 713 in `verify_leaf` of `ObligationRounds`, for O4. |
| The map of the proof hints | `ram`, page 0 | 690 and 682, below. |
| The folded indices in the stream of the proof hints | `ram`, page 0 | 690 and 682, below. |
| The quotient values and polynomials in the stream of the proof hints | `ram`, page 0 | The checks at a random point γ below: error 689 for full rounds, 686 for the final round. |
| Up to 9 words after the stream | `ram`, page 0 | Nothing: they enter only γ. |

Section [Open Items](#open-items), item 4, concerns the cells of `ram` outside
the two encodings and the proof hints.

V₁ reads the digests with `merkle_step`, one digest per layer of the tree. A
path from a leaf of a tree over n leaves has log₂ n digests. The paths come in
this order:

| Block | Tree | Leaves | Digests |
| :--- | :--- | :--- | :--- |
| i, for i = 1, …, M + 1 | vᵢ₋₁ | the distinct folded indices of round i, in the order of their first occurrence among the sampled indices | log₂(\|Lᵢ₋₁\| / 𝗄) per leaf |
| M + 2 | main table | the t₀ indices sampled in round 1 | t₀ · log₂ \|D\| |
| M + 3 | auxiliary table | the same | t₀ · log₂ \|D\| |
| M + 4 | quotient table | the same | t₀ · log₂ \|D\| |
| M + 5 | the tree of each obligation that is not direct, in order | the distinct queried points of L of its round, in order of first occurrence | log₂ \|L\| per leaf |
| M + 6 | the tree of each direct obligation, in order, then the word g of each obligation round, in order | the t₀ indices sampled in round 1 | t₀ · log₂ \|D\| per tree |

Here round M + 1 is the final round. Within a table block, the paths come in
the order of the sampled indices. The total is
`StarkVerify::number_of_nondeterministic_digests_consumed`. It depends on the
claim, because the number of distinct folded indices does.

V₁ checks the paths of the STIR blocks after γ, in `merkle_loop`. Hashing a
leaf overwrites the sponge, so V₁ records, per round, the root, the folded
length L = |Lᵢ₋₁| / 𝗄, the folded indices and the leaves, and checks all
paths after the final round. For each leaf, `merkle_leaf_loop` computes
`Tip5::hash_varlen` of its 3𝗄 words, as the Rust verifier hashes a leaf,
inlined: `sponge_init`, `sponge_absorb_mem`, the padding of `hash_varlen`, and
`sponge_squeeze`. It then applies `merkle_step` from the node index L + f of
the leaf with folded index f, until the node index is 1. Here f < L, since f
is a sampled index masked with L − 1 (690). The order of the checks does not
matter (section [The Checks](#the-checks)).

The leaves of the obligations' trees are hashes of rows too, so
`ObligationRounds` checks the paths of block M + 5 after the last challenge
as well, in `openings_label`. Each round records, in the plan entry of its
obligation, the list of its distinct queries and the pointer to the values it
read. `round_leaves_loop` then hashes each row of c values with `HashVarlen`
and applies `merkle_step` from the node index |L| + q.

**The proof hints.** The proof hints are the words that `ProofHints`
describes: a *map* of 2|L₀|/𝗄 words, followed by a *stream*.
`StarkVerify::proof_hints` computes them. `StirVerify` asserts that the first
and the last address of the hints lie in page 0 (691). V₁ never writes page 0:
`DynMalloc` allocates from page 1 on, and the static allocations lie at the
top of the field.

The stream holds, in order, per round i = 1, …, M + 1, with L = |Lᵢ₋₁| / 𝗄:

- the distinct folded indices u₀, u₁, … of the round's queries, in order of
  first occurrence, one per revealed leaf;
- for i ≥ 2: for every point w ∈ Wᵢ₋₁ in order of the leaves, a value q_w,
  which should be (g(w) − Aᵢ₋₁(w)) / Zᵢ₋₁(w), where g(w) is the revealed value
  of vᵢ₋₁ at w;
- for i ≤ M: the nᵢ coefficients of Aᵢ, then the nᵢ coefficients of the
  polynomial Mᵢ below;
- for i = M + 1: the coefficients of H = Σ (P − P(p)) / (X − p) over p ∈ G,
  as many as P has.

The polynomial Mᵢ is

```text
Mᵢ = Σ (Aᵢ − 𝖠𝗇𝗌ᵢ(p)) / (X − p) over p ∈ Gᵢ
   + Σ (Aᵢ − Aᵢ(w) + q_w (Zᵢ − Zᵢ(w))) / (X − w) over w ∈ Wᵢ.
```

The map holds, for each round, the position k of uₖ at the offset L + uₖ.
The folded lengths of the rounds are distinct powers of 2, so the rounds use
disjoint offsets, in [L, 2L).

*The folded indices.* V₁ samples the indices of a round as
`Tip5::sample_indices` does (section [Transcript](#transcript)). For each
sampled index, with folded index f, it reads pos = map[L + f] and asserts that
u_pos = f and that pos is at most 1 plus the largest position so far (690).
After the last index, it asserts that the number of revealed leaves is 1 plus
the largest position (682). These checks make u₀, u₁, … the distinct folded
indices in order of first occurrence, and their number that of the revealed
leaves. Proof: map is a function, so one f has one position, and u_pos = f
gives distinct f distinct positions. A position enters the set of positions
seen only as 1 plus the largest so far, so the k-th distinct folded index to
occur has position k. By 682, the positions seen are 0 to the number of leaves
minus 1, and each is read: so u has no further entries.

*The point γ.* After the last squeeze of the transcript, V₁ absorbs the
stream into the sponge, rounded up to a multiple of 10 words, the rate of
Tip5, and squeezes; γ ∈ 𝔼 is three words of the result. It squeezes again
until γ^𝗄 ∉ 𝔽 and γ is no out-of-domain point (`sample_gamma`). Then it checks:

- For each full round i (689):

  ```text
  Σ (Aᵢ(γ) − 𝖠𝗇𝗌ᵢ(p)) / (γ − p) over p ∈ Gᵢ
    + Σ (Aᵢ(γ) + q_w Zᵢ(γ) − g(w)) / (γ − w) over w ∈ Wᵢ = Mᵢ(γ).
  ```

  Here Aᵢ(γ) and Mᵢ(γ) come from the coefficients in the stream, by Horner's
  rule, and Zᵢ(γ) = ∏(γ − p) over p ∈ Gᵢ from the points of Gᵢ. V₁ computes
  the sum over w as Aᵢ(γ) · Σ_x 𝗄γ^(𝗄−1) / (γ^𝗄 − x^𝗄) over the roots x of the
  leaves, plus Σ (q_w Zᵢ(γ) − g(w)) / (γ − w).
- For the final round (686): Σ (P(γ) − a(p)) / (γ − p) over p ∈ G = H(γ),
  where a(p) is the value that V₁ folded at p.

These checks bind the stream: they pass on wrong values only if γ is a root of
a nonzero polynomial of low degree. The points of Gᵢ other than its
out-of-domain points lie in Lᵢ₋₁^𝗄, which is disjoint from Lᵢ ⊇ Wᵢ, as the
chapter Completeness shows for STIR, and its out-of-domain points lie outside
the base field, which contains Wᵢ. So Gᵢ and Wᵢ are disjoint. The left side of
689, as a rational
function of γ, has a pole at p ∈ Gᵢ unless Aᵢ(p) = 𝖠𝗇𝗌ᵢ(p), and a pole at
w ∈ Wᵢ unless q_w = (g(w) − Aᵢ(w)) / Zᵢ(w), because the points of Gᵢ ∪ Wᵢ are
distinct and only one term has a pole at each. Multiplied by
∏(γ − p) ∏(γ − w), the difference of the two sides is a polynomial of degree
less than 2nᵢ + |Wᵢ|, nonzero unless all these equalities hold and Mᵢ is the
polynomial above. Since Aᵢ has nᵢ coefficients, Aᵢ(p) = 𝖠𝗇𝗌ᵢ(p) on Gᵢ makes
Aᵢ the interpolant. In the final round, the same argument shows P(p) = a(p) on
G, with a polynomial of degree less than |G| + deg P + 1.

γ depends on all the values that the identities depend on. The sponge state
after the transcript depends on the claim, the roots, the out-of-domain
values and the challenges; the stream is absorbed after it; and the revealed
leaves, which the transcript does not absorb, are fixed by the roots unless
the prover finds a collision of Tip5 (S5). If Tip5 is a random oracle, each
attempt gives a γ that is uniform in a set S ⊆ 𝔼 with |S| > (1 − 2⁻¹²⁰)|𝔼|,
the set of the conditions above, and independent of the identities; this
multiplies the bound below by less than 1 + 2⁻¹¹⁹. So a
prover that evaluates Tip5 Q times passes a false identity with probability at
most

  ε_ND := Q · D / |𝔼|,

with D the largest of 2nᵢ + |Wᵢ| over the full rounds and |G| + deg P + 1.
Since nᵢ ≤ tᵢ₋₁ + sᵢ, |Wᵢ| ≤ 𝗄 tᵢ, |G| ≤ t_M and deg P ≤
`Stir::final_degree`, D is at most 596 for the default parameters and 1197 in
the proven regime, over 8 ≤ log₂ N ≤ 28. With |𝔼| > 2¹⁹¹, ε_ND < Q · 2⁻¹⁸⁰.

The paths are bound by the following argument. A node of a tree has a node
index; the root has index 1, and the children of node j have indices 2j and
2j + 1. One `merkle_step` does this:

- It reads a digest s, the sibling, from `NonDeterminism`.
- If the node index j is even, it replaces the current digest d by hash(d, s).
  If j is odd, by hash(s, d).
- It replaces j by ⌊j / 2⌋.

The loop stops at j = 1. Its last digest is a candidate for the root, and
`assert_vector` compares it with the committed root.

An accepted path *assigns* a digest to each node it touches: to the nodes on the
path the digests it computes, and to their siblings the digests it reads. Now
suppose two accepted paths of one tree assign different digests to the same
node. Both paths assign the committed root to node 1. Follow the two paths up
from that node. At the first node to which both assign the same digest, the two
preimages are different. That is a collision of Tip5.

So without a collision, the accepted paths of one tree assign one digest to each
node they touch. These digests contain an authentication structure for the
opened leaves, in the format of `MerkleTreeInclusionProof`. Put this
authentication structure into π in place of the one there. The result is the
proof π' ≃ π of clause 2. The Rust verifier reads the authentication
structures only in `MerkleTreeInclusionProof::verify`, and does not absorb them.
So every Rust check other than S5, C15 and O4 has the same outcome on π' as
on π.

## Transcript

Both verifiers keep one sponge, the *transcript*. Both start it in the state of
`Tip5::init()`. The Rust verifier gets it from `ProofStream::try_from`, which
sets the sponge to `Tip5::default()`, the same state. The tasm verifier calls
`sponge_init` at its entry point.

A proof item is absorbed if its `include_in_fiat_shamir_heuristic` is true.
Both verifiers absorb such an item when they dequeue it:

- The Rust verifier applies `pad_and_absorb_all` to the encoding of the item.
- `DequeueNextAs` applies `AbsorbMultiple` to the discriminant and the payload
  if the item has static size. Otherwise it applies `PadAndAbsorbAll` to the
  discriminant, the length of the payload, and the payload. In both cases it
  absorbs the same elements as the Rust verifier.

The two verifiers absorb and squeeze in this order:

| # | Rust verifier | tasm verifier |
| :--- | :--- | :--- |
| 1 | `alter_fiat_shamir_state_with(claim)` | `InstantiateFiatShamirWithClaim` |
| 2 | dequeue `Log2PaddedHeight` | `DequeueNextAs` |
| 3 | dequeue `MerkleRoot` (main) | `DequeueNextAs` |
| 4 | `sample_scalars(Challenges::SAMPLE_COUNT)`: 𝛘 | `NewGenericDynClaim` |
| 5 | dequeue `MerkleRoot` (auxiliary) | `DequeueNextAs` |
| 6 | `sample_scalars(1)`: κ | `SampleScalarsStaticLengthDynMalloc`, with `num_elements: 1` |
| 7 | dequeue `MerkleRoot` (quotient) | `DequeueNextAs` |
| 8 | `Stark::sample_out_of_domain_point`: α | `SampleScalarOutsideBaseField`, with `log2_power: 2` |
| 9 | dequeue 4 out-of-domain rows, 2 out-of-domain quotient segments | `DequeueNextAs`, six calls |
| 10 | `LinearCombinationWeights::sample`, which is `sample_scalars(3)`: μ, ν, γ | `SampleScalarsStaticLengthDynMalloc`, with `num_elements: 3` |
| 10a | if c has obligations, `ObligationPlan::verify`: if one is direct, `sample_scalars(3)`; for each other one, `sample_scalars(1)`, dequeue `MerkleRoot`, `sample_points_outside_base_field(s)`, dequeue `StirOutOfDomainValues`, `sample_indices(\|L\|, t)`, dequeue `ObligationValues` and `AuthenticationStructure`, `sample_scalars(1)`; then `sample_scalars(1)` | `ObligationRounds`: `SampleScalars`, `SamplePointsOutsideBaseField`, `DequeueNextAs`, `SampleIndices`, in the same order (section [The Obligation Rounds](#the-obligation-rounds)) |
| 11 | `Stir::verify`: dequeue `MerkleRoot` | `DequeueNextAs` |
| 12 | for each full round i: `sample_points_outside_base_field(1)`: zᵢ₋₁; dequeue `MerkleRoot`; `sample_points_outside_base_field(sᵢ)`; dequeue `StirOutOfDomainValues`; `sample_indices`; dequeue `StirResponse`; `sample_points_outside_base_field(1)`: ψᵢ | `StirVerify`, `round_loop`: `SampleScalarOutsideBaseField` (`log2_power: 0`), `DequeueNextAs`, `SamplePointsOutsideBaseField`, `DequeueNextAs`; `process_queries`: `dequeue_response`, then `sample_loop` or `sample_loop_out`; `SampleScalarOutsideBaseField` (`log2_power: 0`) |
| 13 | final round: `sample_points_outside_base_field(1)`: z_M; dequeue `Polynomial` | `StirVerify`, `final_round`: `SampleScalarOutsideBaseField` (`log2_power: 0`), `DequeueNextAs` |
| 14 | final round: `sample_indices`; dequeue `StirResponse` | `process_queries`: `dequeue_response`, then `sample_loop` |

No `StirResponse` item is absorbed, and no `ObligationValues` item: after
step 14 and the openings of the tables, both verifiers dequeue an
`ObligationValues` and an `AuthenticationStructure` per committed word, which
changes neither transcript. `dequeue_response` reads a
`StirResponse` as `DequeueNextAs` reads an item, without absorbing it, and
checks its encoding (692; see C1).

After step 14, the Rust verifier neither absorbs nor squeezes, so its
transcript ends there. The tasm verifier's transcript ends there too: in
`finish`, it then absorbs the stream of the proof hints and squeezes γ
(section [Inputs](#inputs-from-nondeterminism)), which samples no challenge of
the Rust verifier. After that, it calls `sponge_init` a second time, to hash
the first STIR leaf whose path it checks.

The test helper `test_verify_and_report_basic_features` in `stark_verify.rs`
checks the table on honest proofs. It compares two sponge states:

- the sponge state of V₁ on reaching the label `finish` of `StirVerify`, and
- the sponge state at the end of the Rust transcript, which
  `StarkVerify::replay_rust_verifier_transcript` computes. The replay calls the
  same `ProofStream` methods as `Verifier::verify`, in the same order, and calls
  `Stir::verify` itself.

The tests that call this helper cover both memory layouts, the expansion
factors 4 to 32, the shortest execution, and a claim with a direct obligation
and two obligation rounds, at the default folding factor.
The tests `verify_from_stored_proof_output` and `verify_two_proofs` do not
call it. The tests in `stir.rs` run `StirVerify` alone, at the folding factor
that the environment variable `LOG2_K` selects. For proofs that are not
honest, the argument is the table above.

`sample_loop` and `Tip5::sample_indices` compute the same indices. Both
squeeze 10 elements at a time until they have the requested number of
indices, and drop the remaining elements of the last squeeze. Both skip the
element p − 1. Both reduce the lower 32 bits of each remaining element modulo
the length of the domain; the tasm verifier does this with `split`, then `and`
with the length minus 1. `sample_loop_out`, used in the first round, does the
same and also writes each index and the value of v₀ at it to the output.

## The Checks

The checks are numbered as follows:

- C1 to C16 are the rows of the table in section *Verifier Checks* of the
  chapter Soundness, in order. C6 to C13 are the rows of FRI, and do not apply.
- S1 to S8 are the rows of the table in section *Verifier Checks* of the
  chapter STIR Soundness, in order. S8, f₀(x) = y(x), is C16.
- C17 to C20 are the four items, in order, of the list of checks in the chapter
  Soundness that the chapter does not rely on.
- P1 to P5 are panics of the Rust verifier. A panic counts as a rejection.

Each row below names the tasm instructions that perform the check. A number in
parentheses is an error ID, of `assert error_id` or `assert_vector error_id`.

### Checks the Chapter Relies On

| # | Check | tasm |
| :--- | :--- | :--- |
| C1 | The proof decodes to a sequence of proof items. | `vm_proof_iter::New` checks the size indicators of the proof (300, 301). `DequeueNextAs` checks the size indicators of each item: with error 620 if the item has static size, with two `eq assert` otherwise. `dequeue_response` checks the size indicators of a `StirResponse`: those of the item, of its authentication structure and of its leaves (692), and, in `unique_loop`, those of each leaf (683, 684). Decoding a `Polynomial` rejects a trailing zero coefficient; `DequeueNextAs::verify_last_xfe_is_non_zero_if_payload_is_polynomial` checks this with `assert`. |
| C2 | Each item is of the kind the protocol expects next. | `DequeueNextAs` compares the discriminant with `eq assert`, and `dequeue_response` with `eq assert` (692). The calls of both come in the order of section [Transcript](#transcript). |
| C3 | No item is missing. | `Drop` (50, 60). If V₁ dequeues past the last item, the item count exceeds the total, and 60 fails. |
| C4 | 8 ≤ log₂ N ≤ 28 | `push 29 dup 1 lt assert error_id 238`; `push 8 dup 1 lt push 0 eq assert error_id 239` |
| C5 | The quotient equation holds. | `AirConstraintEvaluation`, `DivideOutZerofiers` and `InnerProductOfXfes` compute Σⱼ κⱼ qⱼ(α) / Zⱼ(α), where Zⱼ is the zerofier of constraint j. Two calls of `HornerEvaluation` compute Σᵢ αⁱ σᵢ over 0 ≤ i < k, plus Σᵢ (ζα)ⁱ⁻¹ τᵢ over 1 ≤ i ≤ k. `assert_top_two_xfes_eq` (230, 231, 232) compares the two sides. The claim enters the equation through `NewGenericDynClaim`, which computes the terminals as `Challenges::new` does. |
| C14 | t rows of the main, auxiliary and quotient tables are opened. | `assert` with errors 235, 236 and 237, and with error 41 inside `VerifyTableRows` |
| C15 | The opened rows are in the trees of the main, auxiliary and quotient tables. | `VerifyTableRows`, once for each of `ColumnType::Main`, `Aux` and `Quotient`: `HashStaticSize` computes the leaf, a loop of `merkle_step` computes the root, and `assert_vector` (40) compares it with the committed root. |
| C16 | f₀(x) = y(x), where y(x) is computed from the opened rows | `main_loop_body` computes y(x), and `assert_top_two_xfes_eq` (230, 231, 232) compares it with f₀(x). |

The STIR checks are in `StirVerify`, in `verifier/stir.rs`:

| # | Check | tasm |
| :--- | :--- | :--- |
| S1 | The proof decodes, and each item is of the kind the protocol expects next. | C1 and C2. |
| S2 | Each full round sends sᵢ out-of-domain values. | `eq assert` (681) in `round_loop` |
| S3 | Each round reveals the expected number of stacks of values: one per distinct folded index. | The checks 690 in `accept` count the distinct folded indices, with the map of the proof hints; `eq assert` (682) in `process_queries` compares the count with the number of leaves (section [Inputs](#inputs-from-nondeterminism)). |
| S4 | Each stack has 𝗄 values. | `assert` on the size indicator of each leaf (683) and on its length (684), in `unique_loop` |
| S5 | The revealed values are in the tree of the committed word. | `merkle_leaf_loop`, in `merkle_loop`: the leaf `hash_varlen` of each stack, a loop of `merkle_step` from its folded index, and `assert_vector` (693) against the root of its round (section [Inputs](#inputs-from-nondeterminism)) |
| S6 | The final polynomial has degree less than d_M / 𝗄. | `lt assert` (685) checks that the number of coefficients is at most `Stir::final_degree` + 1. The last coefficient is not zero, by C1, so this is the same as degree ≤ `final_degree`. |
| S7 | The final polynomial agrees with the folded values at the final queries. | The check at γ with error 686 (section [Inputs](#inputs-from-nondeterminism)). It passes if and only if the Rust check passes, except with the probability ε_ND. |
| S8 | f₀(x) = y(x) at the point x of each first-round query | C16. |

S2 and S4 are the checks `IncorrectNumberOfOutOfDomainValues` and
`IncorrectRevealedLeafLength`. Before they were added to the Rust verifier, a
proof with too few out-of-domain values or a short leaf made it panic, by an
index out of bounds.

`DeriveStirFromStark` writes the STIR parameters of the tasm verifier into
memory. They equal those of `Stark::stir`: |D|, o, ω, t₀, t_M,
`Stir::final_degree`, M, an upper bound on the length of the proof hints, and
(tᵢ, sᵢ) for each full round. The test `parameters_in_memory_match_rust`
compares them for every log₂ N from 8 to 28. The folding factor 𝗄 is not in
memory: it is the parameter of `StirVerify::<𝗄>`, which `stir_verify_for`
takes from `Stark::stir`.

The values that the checks compare are computed as in `Stir::verify`. Let z
be the folding challenge of the round, zᵢ₋₁ in section
[Transcript](#transcript).

- A leaf with folded index f, read in round i, has the root x and the points
  wⱼ = x · ω'ʲ, 0 ≤ j < 𝗄, of section [Notation](#notation); its quotient-set
  point is x^𝗄. `unique_loop` computes x = oᵢ · ωᵢ^f with `pow`.
- In round 1, the answer at x^𝗄 is the value at z of the polynomial of degree
  less than 𝗄 through the 𝗄 values vⱼ at the points wⱼ, as
  `initial_in_domain_answers` computes with `fast_coset_interpolate`. V₁
  computes it, in `fold`, by the barycentric formula
  c · Σ vⱼ wⱼ / (z − wⱼ), with c = (z^𝗄 / x^𝗄 − 1) / 𝗄. This is the same
  value, since the Lagrange polynomial of wⱼ for the zerofier X^𝗄 − x^𝗄 is
  (X^𝗄 − x^𝗄) wⱼ / (𝗄 x^𝗄 (X − wⱼ)). The formula divides by z − wⱼ,
  which is not 0, since z lies outside the base field.
- In later rounds, the Rust verifier first replaces each value g at a point
  w by the quotient (g − Aᵢ₋₁(w)) / Zᵢ₋₁(w), and multiplies it by the degree
  correction (1 − (ψw)^e) / (1 − ψw), with e = nᵢ₋₁ + 1 and ψ the challenge
  ψᵢ₋₁, or by e if ψw = 1, as in `subsequent_in_domain_answers`. V₁ reads the
  quotient q_w from the proof hints instead; 689 binds it. In `fold_dc`, it
  computes c · Σ q_wⱼ (1 − cⱼ) ω'ʲ / ((a − ω'ʲ)(1 − s ω'ʲ)), with a = z / x,
  s = ψx and cⱼ = (ψ wⱼ)^e. This is the barycentric formula above, applied to
  the corrected values, since wⱼ / (z − wⱼ) = ω'ʲ / (a − ω'ʲ) and
  (1 − (ψwⱼ)^e) / (1 − ψwⱼ) = (1 − cⱼ) / (1 − s ω'ʲ). The powers ω'ʲ are
  constants of the code, and cⱼ₋₁ = cⱼ · ω'^(−e). The formula divides by
  a − ω'ʲ and by 1 − s ω'ʲ, neither of which is 0, since z and ψ lie outside
  the base field, and so do a = z/x and s = ψx.
- The quotient set is the in-domain points first, in order of the leaves,
  then the out-of-domain points, as `unique_by` keeps them. A point repeated
  among the queries has one leaf and one answer. Both verifiers sample the
  out-of-domain points distinct and outside the base field, which contains
  every domain (`ProofStream::sample_points_outside_base_field` and
  `SamplePointsOutsideBaseField`), so `unique_by` removes none of them and
  `collect_ood` appends them all.

The tasm verifier performs S5 after S6 and S7, and after γ; the Rust verifier
performs it in each round. The tasm verifier also checks the agreement of the
folded values with the next round (689) and S7 (686) only after the last
squeeze, at γ; the Rust verifier uses the folded values as they are computed.
The order of the checks does not matter, for two reasons. A verifier rejects if
any one check fails, whatever the order. And the order does not change the
transcript (section [Transcript](#transcript)).

In C15, both verifiers open the rows at the indices that STIR sampled in its
first round. In the Rust verifier these are `Postscript::first_round_indices`;
in the tasm verifier, `StirVerify` returns them. The leaf of a row is
`Tip5::hash_varlen` of the row. `HashStaticSize` computes the same digest:
since the row has static length, `sponge_init`, absorbing and `sponge_squeeze`
is `hash_varlen`.

In C16, y(x) uses the weights that step 10 of the transcript samples. The Rust
verifier expands μ, ν and γ into one weight per batched word in
`LinearCombinationWeights::sample`: μ⁰, …, μ^(w−1) for the w main and auxiliary
columns, then ν⁰, …, ν⁴, then γ⁰, …, γ³. The value y(x) is
γ⁰ e₀ + γ¹ e₁ + γ² e₂ + γ³ e₃, with the four DEEP values e₀, …, e₃ below.

The tasm verifier addresses its weights by the same slot numbers, counting
extension field elements from `*beqd_ws`, but writes only the slots it reads.
It never writes a power of μ: `HornerOfTwoRows` takes μ, μ² and μ³ from the
stack, so the w weights of the main and auxiliary columns, slots 0 to w−1, stay
unwritten, and `write_alpha_powers` puts μ, μ² and μ³ into slots 0, 1 and 2 of
the region that step 10 sampled. The remaining slots hold, written by
`write_powers` and `write_powers_times_top` in this order:

| Slots | Contents | Read for |
| :--- | :--- | :--- |
| w + 5 to w + 8 | γ⁰, γ¹, γ², γ³ | the four DEEP words |
| w to w + 3 | −γ²·ν⁰, …, −γ²·ν³ | e₂, the segments s₀ to s₃ |
| w + 9 to w + 12 | −γ³·ν¹, …, −γ³·ν⁴ | e₃, the segments s₁ to s₄ |

Slot w + 4, the fifth segment weight, is read for neither e₂ nor e₃ and is left
unwritten. The Rust verifier's layout ends at slot w + 8; the four slots
w + 9 to w + 12 are the tasm verifier's own, so its region is larger by four
slots. The order matters: step 10 samples μ, ν and γ into slots 0, 1 and 2,
and `write_alpha_powers` overwrites slots 1 and 2, so it runs after the two
writes that read ν and γ from there.

Folding γ² into the segment weights of e₂, and γ³ into those of e₃, saves two
multiplications of the assembled DEEP value by a weight, since y(x) needs γ²e₂
and γ³e₃. The sign is folded in with them: `Stark::deep_update` computes
(v(x) − v(β)) / (x − β), and the tasm verifier computes the same quotient with
numerator and denominator negated, as the end of this section states. Each is a quotient (v(β) − v(x)) / (β − x). Here v is
a linear combination of columns or segments, v(x) is its value on the opened
row at x, and v(β) is its value on the out-of-domain row or segments, as the
prover sent them.

- e₀ and e₁: v is the combination of the main and auxiliary columns with the
  powers of μ, and β is α for e₀, gα for e₁. The tasm verifier computes v(x)
  with `HornerOfTwoRows { main_is_extension: false }`, and v(α) and v(gα) once,
  before the loop, with `main_is_extension: true`. Horner's rule evaluates the
  same polynomial in μ that the Rust verifier sums term by term in
  `linearly_sum_main_and_aux_row`, so the two agree for every row.
- e₂: v = ν⁰ s₀ + … + ν³ s₃, and β = αᵏ.
- e₃: v = ν¹ s₁ + … + ν⁴ s₄, and β = (ζα)ᵏ.

For e₂ and e₃, the tasm verifier uses `InnerProductOfXfes { length: 4 }`, on
the opened segments and on the out-of-domain segments. The Rust verifier
computes v(x) as `shared_part`, the combination of s₁, …, s₃, plus the term
of s₀ or of s₄. It computes v(β) with `dropping_back(1)` or `skip(1)` on the
segments.

`Stark::deep_update` computes (v(x) − v(β)) / (x − β). This is the same
quotient, with numerator and denominator negated.

### Checks the Chapter Does Not Rely On

| # | Check | tasm |
| :--- | :--- | :--- |
| C17 | `LdtParameterError`, `ArithmeticDomainError` | `DeriveStirFromStark` fails (680) exactly on the log₂ N from 8 to 28 for which `Stark::stir` fails, and on all others. Where the Rust verifier calls `ArithmeticDomain::generator_for_length` on H, the tasm verifier calls `PrimitiveRootOfUnity` (140) on \|H\| = \|D\| / (2 · expansion factor). |
| C18 | `IncorrectNumberOfRowIndices`, `IncorrectNumberOfLowDegTestValues` | The number of revealed values: `assert` (234). The number of indices is t₀ by `sample_loop_out`. |
| C19 | `LdtVerificationError::MerkleTreeError` | No check is needed. The STIR verifier builds no Merkle tree. |
| C20 | `SuperfluousProofItems` | `Drop` (50, 60), in `call {drop_vm_proof_iter}`. The tasm verifier performs it after dequeuing the last item, which is before C16. The Rust verifier performs it last. |

### Panics

| # | Rust panic | tasm |
| :--- | :--- | :--- |
| P1 | A zerofier at α is 0, in `XFieldElement::inverse`. | Cannot happen: both verifiers sample α with αᵏ outside the base field, which contains every root of a zerofier (`Stark::sample_out_of_domain_point`, `SampleScalarOutsideBaseField`). |
| P2 | A queried point of D equals α, gα, αᵏ or (ζα)ᵏ, in `Stark::deep_update`. | Cannot happen: αᵏ ∉ 𝔽 implies that none of these lies in 𝔽 ⊇ D. |
| P3 | A point w of a leaf of a later round is a point of the previous quotient set, in the division by Z(w) in `subsequent_in_domain_answers`. | Cannot happen: the out-of-domain points lie outside 𝔽, which contains w and every other point of the quotient set. |
| P4 | \|D\| ≥ 2³², in `ProofStream::sample_indices`. | Cannot happen: for log₂ N ≤ 28, `Stark::stir` gives \|D\| ≤ 2³¹. |
| P5 | `Polynomial::interpolate` meets a repeated point. | Cannot happen: `unique_by` removes repeated points from the quotient set. |

## The Obligation Rounds

If the claim has obligations (TIP-0010), both verifiers decide them between
steps 10 and 11 of section [Transcript](#transcript). The Rust verifier does so
in `ObligationPlan::new` and `ObligationPlan::verify`, in `stark/obligations.rs`
of triton-vm; the tasm verifier in `ObligationRounds`, in
`verifier/obligations.rs`. `StarkVerify` calls `ObligationRounds` at four
points:

- it stores the pointer to c after `New`;
- it runs the rounds before `StirVerify`;
- it reads the openings of the committed words after the authentication
  structure of the quotient table, before `Drop`;
- in `main_loop_body`, if the flag that the rounds set is 1, it adds
  Σ_b ξ^(b+1)·h_b(x) to the DEEP value before the comparison of C16.

The rounds write the flag at their entry, before any read, so a preset value
of its cell does not matter. All other state of `ObligationRounds` is written
before it is read: the variables and tables in static memory, and the columns,
the plan and the arrays in a page from `DynMalloc` (see item 4). The arrays
take fewer than 3 times the sum of the bounds `obligation_proof_len`, which
counts 9 words for every point, so fewer than 2²⁷ words, and stay in that page.

**The plan.** For each obligation, both verifiers compute the same
classification and parameters. An obligation is direct if |L| = |D| and
d − m ≤ d_y. Both relabel each obligation (chapter Obligation Soundness):
the Rust verifier with `Obligation::relabeled`, the tasm verifier with the
factor ρ, which `load_obligation` computes as o_D/o for a direct obligation
and 1/o otherwise, and by which `combined_pairs` multiplies each point. The Rust verifier computes the numbers of
queries and of out-of-domain points of an obligation round with f64, in
`num_in_domain_queries` and `num_ood_queries`. `ObligationRounds` reads them
from tables. It computes the tables at compile time with
`Stark::obligation_num_queries` and `Stark::obligation_num_ood_points`, the
functions that the Rust plan calls, over all arguments from 0 to 32. An
argument for which they fail is stored as 2³² − 1 and rejected (711). The
indices are:

- log₂|L| − ⌈log₂ B⌉ for the number of queries;
- (⌈log₂ B⌉, log₂|D| − ⌈log₂ B⌉) for the number of out-of-domain points.

The verifier computes ⌈log₂ n⌉ as `log_2_floor` of 2n − 1. If b ≤ |D|, then
⌊log₂(|D|/b)⌋ = log₂|D| − ⌈log₂ b⌉, whether b is a power of 2 or not. This is
the integer logarithm that the Rust plan computes.

**The quotients.** Let a column have width c, the points xᵢ and the values
vᵢ,ₗ, and let u₀, …, u_{c−1} be its row at x. The Rust verifier computes
Σₗ τ^l·(uₗ − Ansₗ(x))/Z(x), where Ansₗ is the interpolant of column l and Z
the zerofier of the points. The tasm verifier computes Σᵢ wᵢ(U − Vᵢ)/(x − xᵢ),
with U = Σₗ τ^l·uₗ and Vᵢ = Σₗ τ^l·vᵢ,ₗ by Horner's rule (`combine`), and
the barycentric weights wᵢ = 1/∏_{k≠i}(xᵢ − x_k). The two are equal,
because 1 = Z(x)·Σᵢ wᵢ/(x − xᵢ) and Ansₗ(x) = Z(x)·Σᵢ wᵢvᵢ,ₗ/(x − xᵢ). Both
verifiers compute the factor of the degree correction as
(1 − (ψx)^e)/(1 − ψx), and as e if ψx = 1.

In the obligation rounds, the tasm verifier computes these quotients in
this form. In the main loop, `term_all` computes the term κ·G·Σᵢ wᵢ(U − Vᵢ)/(x − xᵢ)
of a column, with G the factor of the degree correction, as
G·Σᵢ (cᵢ·U + nᵢ)/(x − xᵢ), where `prepare_loop` computes
cᵢ = κ·wᵢ and nᵢ = −κ·wᵢ·Vᵢ once, after the last challenge, and the
opening of the row has left U in the first three words of the row's slot
(O4). This is the same sum, and `term_points` evaluates cᵢ·U with
`xx_dot_step`. It multiplies by G only if e ≠ 1, since G = 1 for e = 1.

If every column has e = 1, and the columns have fewer than 2^16 points
together, `kappas` sets `v_fast`, and the tasm verifier sums the terms of all
columns by point instead. `groups_build` puts each point p of the columns in
one group, with the sum N_p of the nᵢ of all pairs (column, i) with xᵢ = p.
After the openings of a column, `dot_column` adds cᵢ·U_q to the
entry A_p\[q\] of its group for every query q; the first column of a group
starts from N_p instead, so every entry is written before it is read. In
the main loop, `term_groups` adds A_p\[q\]/(x − p) for each group. This is
Σ_p Σ_{xᵢ = p} (cᵢ·U + nᵢ)/(x − p), the sum of the terms of all
columns, in another order.

**The queries.** Let q be a queried index of L, with x = ω^q on L relabeled
to offset 1. Both
verifiers compute the obligation's quotient value at x from the row at leaf
q, as in the paragraph above. This value and x form a pair of the word g of
the round. Both verifiers authenticate the rows after the last challenge
(section [Inputs](#inputs-from-nondeterminism)), against the same root, in the
same order.

| # | Check | Rust | tasm |
| :--- | :--- | :--- | :--- |
| O1 | Each obligation is well formed. | `Obligation::is_well_formed`, `PlanError::Malformed` | `plan_loop`: `lt`, `eq` and `assert` (710); `plan_loop` checks that c ≠ 0 and `points_loop` that no point lies in L, by the power x^|L| for a point in the base field only, since L lies in the base field, and the number of values must equal c·m (710). Both verifiers check that the points are distinct later, where V₁ computes the barycentric weights in `weights` (710), which take quadratic time: in the direct batch, after its three challenges, and in an obligation round, after the rows. The check log₂\|L\| ≥ 1 only keeps the exponent of \|L\|/2 defined: 1 ≤ m ≤ d − 2 ≤ \|L\|/2 − 2 implies log₂\|L\| ≥ 3. Both verifiers check each obligation completely, well-formedness apart from repeated points before support and the bound on proof size, before the next, so they report the same error for the first obligation that fails. |
| O2 | There are at most `MAX_NUM_OBLIGATIONS` obligations, each obligation that is not direct is supported, and the bounds on proof size hold. | `ObligationPlan::new`, `PlanError::Unsupported` | `plan`: `lt` and `assert` (711), so that the columns and the plan fit below the bump allocator, as compile-time assertions check; `plan_round`: `assert` (711); `fits`: `split`, `lt` and `assert` (711) |
| O3 | The numbers of out-of-domain values, of values of an obligation round and of openings are right. | `IncorrectNumberOfObligationValues` | `eq assert` (712) |
| O4 | The opened values are in the trees of the obligations, of the words g of the rounds and of the committed words. | `ObligationAuthenticationFailure` | `Obligation::leaf` hashes the words of `merkle_leaf_layout`: the entries of the row from the last, three to a chunk of 10 words with a zero last word, after leading zeros that fill the first chunk. For the rows of the rounds, `leaf_hash` writes these words to a buffer, from the row in memory, and absorbs it. For the openings of the committed words, the loop `leaf_c{C}` for the C = ⌈c/3⌉ chunks of a leaf divines its words and absorbs them with `x_absorb_horner3`, which also computes U = Σₗ τ^l·uₗ by Horner's rule at τ, since the entry l is the coefficient of τ^l; the rows of the proof in memory are not read, and U overwrites the first three words of the row's slot. Both give the digest of `hash_varlen` of these words. A loop of `merkle_step` computes the root, and `assert_vector` (713) compares it with the root from the claim or the proof. Both verifiers authenticate the rows of the rounds after the last challenge and after the rows of the three tables, first those of the rounds in order, then the openings of the committed words: V₁ in `openings_label`, the Rust verifier in `ObligationCheck::read_openings`. |
| O5 | C16 with the obligation term: f₀(x) = y(x) + Σ_b ξ^(b+1)·h_b(x) | `ObligationCheck::value` in the linear combination | `term_all` before `assert_top_two_xfes_eq` (230, 231, 232) |

| # | Rust panic | tasm |
| :--- | :--- | :--- |
| P6 | The word g of a round has repeated points among its out-of-domain points and queries, in `Polynomial::lagrange_interpolate`, in `QuotientBatch::new`. | Cannot happen: the out-of-domain points are distinct and lie outside 𝔽, the queries are distinct points of 𝔽. For obligations, O1 excludes repeated points, and `weights` checks it (710). |
| P7 | A point of a column equals the point x of D or L at which it is evaluated, in the division by Z(x). | Cannot happen: for obligations, O1 excludes it; for the word g of a round, relabeling makes L and D disjoint, and the out-of-domain points lie outside 𝔽 ⊇ D. |

The node indices of the trees are below 2³², as `merkle_step` requires:
|L| ≤ 2³¹ by `MAX_LOG2_DOMAIN_LENGTH`, and |D| ≤ 2³¹. The other operands of
`lt`, `pow`, `log_2_floor` and `and` are degree bounds, lengths below 2³², or
exponents below 2³¹.

## Proof of Agreement

**A bound on |D|.** V₁ halts only if 8 ≤ log₂ N ≤ 28 (238, 239), and only if
`Stark::stir` has parameters for N (680). Then |D| ≤ 2³¹, by the test
`parameters_in_memory_match_rust`. If R(c, π) holds, then log₂ N ≤ 28 by C4,
and `Stark::stir` has parameters for N by C17.

**Soundness.** Suppose V₁ halts on (c, π) with some value of `NonDeterminism`.
By section [Transcript](#transcript), V₁ dequeues the same items as the Rust
verifier, absorbs the same items, and squeezes the same challenges. By section
[The Checks](#the-checks), whenever one of C1 to C20, S1 to S8 or P1 to P5
fails in the Rust verifier, the tasm instructions for it fail in V₁; for the
obligation rounds, these are O1 to O5, P6 and P7. There are two exceptions:

- S7, and the values of later rounds: V₁ checks them at γ, and its checks
  pass on a failing Rust check, or on proof hints other than those the Rust
  verifier's values give, only with the probability ε_ND of section
  [Inputs](#inputs-from-nondeterminism). Outside that event, the checks 689
  make Aᵢ the interpolant of 𝖠𝗇𝗌ᵢ and each q_w the Rust verifier's quotient,
  so V₁ folds the same values as the Rust verifier, and 686 makes P agree with
  them on G.
- S5, C15 and O4 check authentication structures, which V₁ does not read. For
  these, the statement holds with π' in place of π. Here π' ≃ π is the proof
  that section [Inputs](#inputs-from-nondeterminism) builds from the accepted
  paths, and the statement fails only if the prover has found a collision of
  Tip5. The other checks have the same outcome on π' as on π.

So the Rust verifier accepts (c, π').

**Completeness.** Suppose R(c, π) holds. `update_nondeterminism` supplies the
authentication paths that
`MerkleTreeInclusionProof::into_authentication_paths` computes from the
authentication structures of π, in the order of section
[Inputs](#inputs-from-nondeterminism). The Rust verifier accepted these
structures, so the paths reach the committed roots. `StarkVerify::proof_hints`
supplies the proof hints, computed by `ProofHints::new` from the postscript of
`Stir::verify` and the revealed leaves: the distinct folded indices in order
of first occurrence, which pass 690 and 682, and the values and polynomials of
section [Inputs](#inputs-from-nondeterminism), which satisfy the identities
of 689 and 686 at every point. They lie in page 0 and pass 691, and their
length is at most the bound that `DeriveStirFromStark` writes.

The identities and the folds of STIR divide, where the Rust verifier does
not, by z − wⱼ, by 1 − ψwⱼ, by γ − p for p ∈ Gᵢ ∪ Wᵢ ∪ G, by γ^𝗄 − x^𝗄 for the
roots x of the leaves, and by γ. None of these is 0. Both verifiers sample z
and ψ outside the base field 𝔽, which contains every wⱼ, and V₁ squeezes γ
again until γ^𝗄 ∉ 𝔽 and γ is no out-of-domain point (`sample_gamma`); every
other point of Gᵢ ∪ Wᵢ ∪ G and every x^𝗄 lies in 𝔽. So V₁ halts.

Each tasm check of section [The Checks](#the-checks) tests the same equation as
the Rust check it is listed with, so it passes when the Rust check passes. The
tasm checks also use instructions that crash on operands of 2³² or more:
`div_mod`, `lt`, `log_2_floor`, `pow`, `split`, `and` and `merkle_step`. Their
operands are at most |D|, a node index below 2 · |D|, the length |L| ≤ 2³¹ of
the domain of an obligation or a node index below 2 · |L|, the size of a quotient
set, the exponent nᵢ + 1, or a position of the map below the number of leaves,
and |D| ≤ 2³¹ by the bound on |D|.

The tasm verifier also performs checks that the Rust verifier does not perform.
V₁ halts on (c, π) only if π passes these as well:

- The size limits of `New` and `DequeueNextAs`:
  - the proof has fewer than 2²⁶ words (302),
  - the proof has fewer than `MAX_NUM_PROOF_ITEMS` items (303), which leaves
    room for six items for each of `MAX_NUM_OBLIGATIONS` obligations,
  - each item of dynamic size has fewer than 2²² words, and a `StirResponse`
    has fewer than 2²² leaves and 2²² digests (692),
  - the proof, its length and their sum are u32 (`pop_count`).

  A proof that the Rust verifier accepts has exactly the items that the claim
  and the parameters determine: C3 and C1 reject a missing or extra item, and
  the checks of the counts fix the length of every item. Without obligations,
  such a proof has fewer than 2²⁰ words for every N ≤ 2²⁸: the rows of the
  three tables take fewer than t₀ · 700 words, their authentication structures
  fewer than 3 · t₀ · 31 · 5, and the rounds of STIR fewer than 2¹⁸. With
  obligations, the plan bounds the words of the items of each obligation by
  `obligation_proof_len` and rejects the claim (711, `UnsupportedObligation`)
  unless each bound is below 2²² and their sum at most 2²⁵. Since t₀ queries
  of the first round and at most 6 items per obligation enter the bound, an
  accepted proof stays within every limit above.
- The challenges are stored where `AirConstraintEvaluation` reads them (233).
  This depends only on the memory layout, not on c or π.
- The checks 689, 690 and 691 of the proof hints. They pass on the proof
  hints that `StarkVerify::proof_hints` supplies, as shown above.

## Open Items

1. **Authentication structures.** Closed: V₁ accepts proofs that differ from
   an accepted proof in the digests of authentication structures, but the
   accepted proof π' is computable from π and the paths of `NonDeterminism`,
   as clause 2 of the ground rules requires (section
   [Definitions](#definitions)).
2. **The bound on N.** Closed: both verifiers accept log₂ N ≤ 28 only (C4).
3. **Completeness at the edges.** Closed: both verifiers reject log₂ N < 8
   (C4, 239), and the plan keeps every proof that the Rust verifier accepts
   within the size limits of V₁ (section
   [Proof of Agreement](#proof-of-agreement)).
4. **Memory outside the encodings.** Clause 2 allows any value of
   `NonDeterminism`, including values of `ram` at addresses outside the
   encodings of c and π and the proof hints. This document does not show that
   V₁ writes each such cell before it reads it. For example, `DynMalloc` reads
   its state from memory before writing it. Error 70 bounds that state, so a
   preset value only selects a different free page, but the pages themselves
   could be preset too. A cell that V₁ reads before writing, and that no check
   binds, is unintended nondeterminism in the sense of the ground rules.
   Closing this item means listing every cell V₁ reads before writing, and
   naming the check that binds each.
5. **Completeness up to bad challenges.** Closed: no division of V₁ can fail
   on an honest proof (section [Proof of Agreement](#proof-of-agreement)).
6. **Soundness up to a bad out-of-domain point.** Closed: out-of-domain points
   lie outside the base field, which contains every Wᵢ.
