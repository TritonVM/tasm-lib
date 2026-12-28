# A PLONK Proof of Two AIR Relations and Their Deferred Checks

This module defines a proof that the AIR relations of two proofs of Triton VM
hold, together with the checks that the verifier defers with them (section
[The Deferred Checks](#the-deferred-checks)), the checks of that proof in
tasm, and its prover in Rust. A two-to-one verifier V₂ that verifies two
proofs uses it in place of performing these checks itself: it runs
[`StarkVerify`](super::stark_verify::StarkVerify)
with [`deferring_air`](super::stark_verify::StarkVerify::deferring_air) on
each proof, then [`PlonkChecks`](checks::PlonkChecks) on the two records that
these runs write. `PlonkChecks` writes three evaluation obligations, which the
claim of V₂ holds, and which the proof of V₂ decides.

The construction is that of PLONK
([Gabizon–Williamson–Ciobotaru](https://eprint.iacr.org/2019/953)), with the
opening proofs replaced by evaluation obligations. Every bound below is
derived on this page.

Section [Agreement](#agreement) states what V₂ guarantees; the soundness of
the construction is the theorem of section [Soundness](#soundness).

## Notation

- 𝔽 is the base field, of order p = 2⁶⁴ − 2³² + 1, and 𝔼 its extension of
  degree 3, with |𝔼| = p³.
- k = 2 is the number of copies, one per inner proof.
- n = 2¹⁶, H = ⟨ω⟩ is the subgroup of 𝔽^× of order n, and
  Z_H := Xⁿ − 1 its vanishing polynomial.
- L₀ and L_{n−1} are the Lagrange polynomials of H at 1 and at ω^{n−1}:
  L₀ = Z_H/(n(X − 1)) and L_{n−1} = ω^{n−1} Z_H/(n(X − ω^{n−1})).
- D, d_y and δ are the domain of the low-degree test of the proof of V₂, the
  degree bound of its code and its radius, as in the chapter Obligation
  Soundness of triton-vm; ρ := d_y/|D| = 1/4 is the rate of that code.

## The Relation

Let π be a proof of Triton VM for a claim c. The *input* x(π) of π is the
list of the following 1,033 elements of 𝔼, in this order, as the Rust
verifier `Verifier::verify` computes them from c and π:

1. the out-of-domain main row and auxiliary row at the out-of-domain point ξ,
   and those at ξ·g for the generator g of the trace domain, 385 + 96 + 385 + 96
   elements;
2. the challenges, `Challenges::COUNT` = 65 elements;
3. the quotient weight α;
4. the inverses of the four zerofiers at ξ: initial, consistency, transition
   and terminal;
5. the out-of-domain value Q of the quotient, which the verifier computes from
   the out-of-domain quotient segments.

The *AIR relation* holds for x if

  Σ_{i < 625} αⁱ · C_i(rows, challenges) · Z⁻¹_{type(i)} = Q,

where C_0, …, C_624 are the constraints of the AIR after degree lowering, in
the order of `MasterAuxTable`'s evaluation functions (initial, consistency,
transition, terminal), and Z⁻¹_{type(i)} is the inverse zerofier of the type
of C_i. (The agreement of the verifiers in module [`verifier`](super) calls the
out-of-domain point α and the quotient weight κ.) This is the equation that `Verifier::verify` checks after it reads the
out-of-domain quotient segments, row C5 of the agreement of the verifiers
(module [`verifier`](super)).

[`AirInputs::of`](air_inputs::AirInputs::of) computes x(π) from c and π by
replaying the transcript of the Rust verifier.

**The record.** A `StarkVerify` with `deferring_air` performs every check of
`StarkVerify` except the AIR relation and the deferred checks of the next
section. In their place, it writes a *record* to an address that it takes as
an argument, with the layout of [`air_inputs::record`]: four pointers to the
out-of-domain rows of x(π) in the memory of the proof; the 10 *binding words*,
which the sponge of `StirVerify` squeezes after it samples its challenge γ;
the elements 2 to 5 of x(π); one element that `StarkVerify` does not write,
the blinder of section [The Protocol](#the-protocol), at offset
[`record::BLINDER`](air_inputs::record::BLINDER), which the prover of the
PLONK proof supplies; the *key* of π; and the list of the *regions* of the
deferred checks, each as its kind, its number of cells, its number of filled
cells and its address. The test
`deferring_verifier_records_the_inputs_of_the_air_relation` of `stark_verify`
checks that the record holds what `AirInputs::of` computes, and that the
AIR relation holds for x(π), for a proof without and a proof with
obligations.

## The Deferred Checks

The *key* of π is the pair of its log₂ padded height and the form of the term
of its obligations: none, or g groups of equal points with exponent e, for
terms whose columns all have e = 1 or are all direct with the same
e ∈ {2, 3}. `StarkVerify` with `deferring_air` fails (error 711) on any other
term. The key fixes the parameters of STIR for π and so the [`Shape`]
(deferred::Shape) of the deferred checks: the number of cells of every
region.

A region is a range of memory; its *cells* are its words, for a region of
words, or its elements of 𝔼, for a region of elements of 𝔼, and a word w is
the cell w ∈ 𝔽 ⊂ 𝔼. Of the cells of a region, the verifier fills a prefix;
the cells beyond it are 0. The *deferred input* y(π) is the list of the cells
of all regions, in the order of `Shape::regions`: the scalars; per call of
STIR, the revealed leaves, the leaf records and the quotient-set values; per
full round, the coefficients of the answer polynomial A and of M and the
out-of-domain pairs; the final polynomial and H; per first-round query, the
batched opened rows and the point, the quotient-segment row and the revealed
value; and the arrays of the groups of the term.

The *deferred relation* holds for y(π) if the equations that
[`deferred::gates`](deferred) builds hold. They are the checks that
`StirVerify` performs after its challenge γ, and the comparison of the DEEP
value with the revealed value that the main loop of `StarkVerify` performs
per query, including the term of the obligations: each gate of `gates`
computes a term of these checks, and each `assert_zero` states one of them.
A leaf slot beyond the unique leaves of a call is 0, flag included; the
flagged inverses of its point and of its power are then 0 by a gate, so that
the slot adds nothing to the sums of the call. Every other division is by a
value with an inverse, `x·i = 1`, which `StirVerify` and `StarkVerify`
require too.

The test `deferred_checks_hold_in_the_circuit` of `stark_verify` runs the
verifier on proofs without obligations and with terms of exponents 1, 2 and
3, and checks that the deferred relation holds for the cells it writes, and
that changing any cell breaks a gate, except γ, at which the identities of
STIR hold for honest cells for every value, the slots of the term that the
key does not use, and the size indicator and length of every leaf, which
`StirVerify` asserts to be 3k + 1 and k.

Every cell is written by the verifier, or is a word of the proof that the
verifier authenticates against a root it absorbed, or asserts to be a
constant. So y(π) is a function of the inner transcript up to the squeeze of
the binding words, as x(π) is.

## The Circuit

[`prover::Circuit`] is an arithmetic circuit 𝒞_κ over 𝔼 for a key κ, with
inputs x₀, …, x_{N_κ−1}: the input of the AIR relation, then one more
element, the *blinder*, then the deferred input, of
[`NUM_CIRCUIT_INPUTS`](air_inputs::NUM_CIRCUIT_INPUTS) + `Shape::num_cells`
elements together. No gate reads the blinder; section
[Zero-Knowledge](#zero-knowledge) explains its role. Its rows are numbered
0 to n − 1, and each row has three wires a, b, c and the five gate selectors
q_M, q_L, q_R, q_O, q_C in 𝔽, which impose the *gate equation*

  q_M·a·b + q_L·a + q_R·b + q_O·c + q_C = 0.

**Input rows.** Rows 0 to m − 1 hold the inputs, for a number m with
3m ≥ N_κ that `PlonkChecks` fixes for all keys: input t sits in row
m − 1 − ⌊t/3⌋, in wire c if t mod 3 = 0, b if t mod 3 = 1, and a if
t mod 3 = 2. Their gate selectors are 0. The cells of these rows beyond the
input, N_κ ≤ t < 3m, hold a variable that a gate sets to 0 (below).

**Gates.** 𝒞 is compiled from triton-vm's `AIR_CIRCUIT`, a list of nodes in
static single-assignment form: columns of the four out-of-domain rows,
challenges, constants in 𝔽, and sums and products of earlier nodes. Each
node becomes an *affine form* κ·v + c, with κ, c ∈ 𝔽 and v a variable or
absent. A column or a challenge is the form 1·x_t + 0 for its input t. A sum
or a product with a constant, or a sum of two forms of the same variable,
gives a new form and no gate. A sum of two forms of distinct variables, and
a product of two forms that both have a variable, give one gate, whose wire c
is a new variable and has q_O = −1. Then come, for each of the four types T
of constraints, Horner's rule at α over the constraints of type T, from the
last constraint to the first, so that constraint s_T + i gets the factor αⁱ:
at most two gates per constraint, a product and a sum, and none for the
first, where the accumulator is the constant 0. Then a product with the
inverse zerofier of T, the power α^{s_T}, where s_T is the index of the first
constraint of type T, by squaring and multiplying, and a product with it;
then the sum over the types, minus Q, and a gate q_L = κ, q_C = c on the
variable v of the result κ·v + c, which states that the AIR relation holds.
Then come the gates of the deferred relation, and last q_L = 1 on a
variable *zero*, which states that zero = 0. The test
`gates_and_wiring_hold_on_random_inputs_that_satisfy_nothing` prints the
size of the AIR part alone: 346 input rows and 8,168 gates. The test
`deferred::tests::print_circuit_sizes` prints that of 𝒞_κ for the keys of
padded heights 2¹⁸ and 2²⁰: 33,584 to 36,873 gates and at most 40,094 rows,
of the n = 65,536 rows. The remaining rows have all selectors 0.

**Wiring.** A *position* is a pair (w, i) of a wire w ∈ {a, b, c} and a row
i. Each position holds at most one variable, and the positions of each
variable form a *cycle* of the permutation σ of the 3n positions; a position
without a variable is a fixed point. The *label* of position (w, i) is
7^w·ωⁱ, with w = 0, 1, 2 for a, b, c. The fixed column σ_w holds at row i the
label of σ(w, i).

**Copies.** Copy j, for inner proof j of key κ_j, is a copy of 𝒞_{κ_j}: it
has its own wires a_j, b_j, c_j on the same n rows, and its own selectors
and permutation columns. The label of position (w, i) of copy j is
7^{w+3j}·ωⁱ; its permutation column is 7^{3j}·σ_{j,w}, where σ_{j,w} holds
the label within copy j.

**The fixed tuple** P is the 17 columns q_{j,M}, q_{j,L}, q_{j,R}, q_{j,O},
q_{j,C}, σ_{j,a}, σ_{j,b}, σ_{j,c} of each copy, then q_in, which the copies
share, interpolated over H, where q_in is 1 on the input rows and 0
elsewhere. [`prover::fixed_root`] commits to it; P depends on the pair of
keys. If the two keys are equal, the two copies have the same circuit, so
their columns are equal, and P is the 9 columns of copy 0 and q_in alone.
`PlonkChecks` then writes the values of copy 0 at ζ into the slots of copy 1
before any check reads them, so the checks read the values of P either way.
The 3k = 6 elements 7^{w+3j} lie in distinct cosets of H: 7
generates 𝔽^×, so 7^e ∈ H only if (p − 1)/n divides e, and 0 < |e − e′| < 6
for any two of them. So all 3kn labels are distinct.

**Lemma 1 (circuit).** Suppose the wires of copy j satisfy the gate equation
in every row, and hold the same value at all positions of each cycle. Then
the inputs of copy j, its values at the input positions, satisfy the AIR
relation and the deferred relation, and its cells N_{κ_j} ≤ t < 3m are 0.

*Proof.* Each gate with q_O = −1 sets its variable to the value of a node of
`AIR_CIRCUIT`, or of a term of the deferred relation, as an affine form of
earlier variables, so by induction over the gates each variable takes the
value of its form, given the inputs. An inverse gate x·i = 1 states that x
has an inverse and sets i to it; a flagged one, x·i = f with a flag
f ∈ {0, 1} that the verifier writes, together with i·(1 − f) = 0, sets i to
x⁻¹ if f = 1 and to 0 if f = 0, as `deferred::gates` defines the term. The
gate of the result then states that the left side of the AIR relation minus
Q is 0, the checks of the deferred relation state its equations, and the gate
of zero states that zero = 0; the cells beyond N_{κ_j} lie in the cycle of
zero. ∎

## The Protocol

The prover [`prover::prove`] and the verifier `PlonkChecks` share one Tip5
sponge, which `PlonkChecks` initializes after both runs of `StarkVerify`.
The blinders b₀, b₁ ∈ 𝔼 are the elements at offset
[`record::BLINDER`](air_inputs::record::BLINDER) of the two records, which
the prover supplies in memory.

0. The verifier reads the keys κ₀ and κ₁ of the two records and takes the
   root of P for the pair from its table; it fails (error 721) if the table
   has no entry for the pair.
1. The sponge absorbs the 10 binding words of record 0, those of record 1,
   and the words of b₀ and b₁ followed by four zeros.
2. The prover commits to the tuple W := (a₀, b₀, c₀, a₁, b₁, c₁) of the
   wire polynomials, each of degree less than n + 171, by a Merkle root. The
   verifier reads the root from the secret input, absorbs it followed by five
   zeros, and squeezes β, γ, r ∈ 𝔼, words 0–2, 3–5 and 6–8.
3. The prover commits to the tuple Z := (z, s, t_G, t_{z,0}, t_{z,1}, t_{s,0},
   t_{s,1}, t_{s,2}). The verifier reads and absorbs its root in the same way
   and squeezes ζ ∈ 𝔼, words 0–2.
   - z is the *permutation accumulator*: z(1) = 1 and, for every x ∈ H,
     z(ωx)·∏_{j,w} (w_j(x) + β·7^{3j}σ_w(x) + γ) = z(x)·∏_{j,w} (w_j(x) + β·7^{w+3j}·x + γ).
   - s is the *input accumulator*: s(1) = 0 and, for every x ∈ H other than
     ω^{n−1},
     s(ωx) = s(x) + q_in(x)·((r³ − 1)·s(x) + Σ_j ψʲ·(r²a_j(x) + r·b_j(x) + c_j(x))),
     with ψ := r^{3m}.
   - The *constraint polynomials* are C_G := Σ_j rʲ·G_j with
     G_j := q_{j,M} a_j b_j + q_{j,L} a_j + q_{j,R} b_j + q_{j,O} c_j + q_{j,C};
     C_{z,0} := L₀·(z − 1); C_{z,1} the difference of the two sides of the
     step of z; C_{s,0} := L₀·s; C_{s,1} := (X − ω^{n−1}) times the
     difference of the two sides of the step of s; C_{s,2} := L_{n−1}·(s − v),
     with v defined in step 4. Each t_C is C/Z_H.
4. The prover sends the values of W, Z and P at ζ and of Z at ζω, in memory.
   The verifier computes

     v := Σ_j ψʲ · Σ_{t < N_{κ_j}} x_{j,t}·rᵗ,

   where x_{j,t} is input t of copy j as the record of inner proof j gives
   it, by Horner's rule over the inputs of each copy, from the last cell of
   its last region to its first input. It reads only the filled cells of a
   region, and multiplies by r to the number of the others in their place,
   so that the cells beyond the filled ones count as 0 whatever memory holds
   there. It
   checks C(ζ) = t_C(ζ)·Z_H(ζ) for the six constraint polynomials, with the
   values of step 4 in place of the polynomials (error 720).
5. The verifier writes three obligations with `write_pcs`: W at ζ, Z at ζ
   and ζω, and P at ζ, with the values of step 4, the root of P of step 0,
   and the degree bound d_y − 2 plus the number
   of points: d_y − 1 for W and P, and d_y for Z. The quotient of each
   obligation then has degree bound d_y − 2, and the obligation verifier
   corrects the three degrees to d_y with the same factor G(ψx, 3) (chapter
   Obligation Soundness). The domain of the
   obligations is D for a proof of V₂ of padded height 2¹⁸, a parameter of
   `PlonkChecks`. For a proof of V₂ of that padded height, the obligations
   are direct; for one of another padded height, they are not, and get
   obligation rounds.

The tests of `checks` check that the values of an instance that satisfies the
six identities pass and give the obligations that `Obligation::stream`
encodes; that changing a value that a check reads, or one of the inputs,
makes the checks fail with error 720; and that a proof of `prover::prove`
for the inputs of two proofs passes and gives the obligations of its
witnesses, and fails for a changed input.

## Soundness

The proof of V₂ decides the three obligations. By the chapter Obligation
Soundness, if that proof is accepted, then, except with its knowledge error,
each obligation *holds* at its radius: there is a tuple of polynomials of
degree less than the degree bound, a *witness*, that takes the values of the
obligation at its points and agrees with the committed words on a common set
of points of D of relative size at least one minus the radius. The committed
words are those that the extractor of that chapter reads from the openings of
the root, so they are fixed when the root is.

**Lists.** For a tuple u of words on D, a degree bound B and a radius δ′, let
List(u, B) be the set of tuples of polynomials of degree less than B that
agree with u on a common set of at least A := ⌈(1 − δ′)·|D|⌉ points of D. A
witness of an obligation with degree bound B, on committed words u, lies in
List(u, B). This set is fixed when u is, before the points and the values of
the obligation. Let ℓ_W be the largest size of List(u, d_y − 1) over 6-tuples
u, and ℓ_Z that of List(u, d_y) over 8-tuples u, at radius δ.

- *Proven regime.* Let L := |List(u, B)| and c_x the number of its members
  that agree with u at x ∈ D, on their common set. Then Σ_x c_x ≥ L·A, and
  Σ_x c_x(c_x − 1) ≤ L(L − 1)(B − 1), since two distinct tuples of
  polynomials of degree less than B agree, in all columns, on at most B − 1
  points. With Σ_x c_x² ≥ (L·A)²/|D|, these give
  L·(A² − |D|(B − 1)) ≤ |D|·(A − B + 1), so L ≤ |D|(A − B)/(A² − |D|B) if
  A² > |D|B, since the right side grows with B for A < |D|. This is the bound
  of the chapter Soundness, eq. (67) of Dao–Kominers–Thaler, with B in place
  of d_y; the count uses only the agreement of two tuples, so it holds for
  tuples as well as for single polynomials.
- *Conjectured regime.* The conjecture of the chapter Soundness gives the
  list size 2^{c₂·H₂(B/|D|)/η_B} for the code RS[D, B] at the radius
  1 − B/|D| − η_B. At radius δ = 1 − ρ − η, η_B = η − (B − d_y)/|D|. This
  page assumes the same bound for tuples, as the chapter Obligation Soundness
  does for the codes of its obligations.

**Lemma 2 (fixed tuple).** If the obligation of P holds at a radius δ′ with
(1 − δ′)·|D| ≥ d_y, then its only witness is P, the fixed tuple of the pair
of keys of the two records.

*Proof.* The root of P is the entry of the table of `PlonkChecks` for the pair
of keys, a constant of `PlonkChecks`, the root of the codewords of P on D. Every opening that verifies against it is a value of
these codewords, unless the prover has found a collision of Tip5; so the
committed words of the obligation are the codewords of P. A witness P̃ of
degree less than d_y − 1 agrees with them, and so with P, on at least
(1 − δ′)·|D| ≥ d_y points of D, more than the degree of P̃ − P. So
P̃ = P. ∎

For direct obligations, δ′ = δ, and (1 − δ)·|D| > d_y = ρ|D| in both
regimes. In the proven regime, 1 − δ ≥ √ρ₋ + η with ρ₋ = ρ − 1/|D|, and
√ρ₋ > 1/4 = ρ, as |D| > 16. In the conjectured regime, 1 − δ = ρ + η with
η > 0.

**Theorem.** Suppose V₂ halts, its three obligations hold at radius δ, and
the prover has found no collision of Tip5. Then both inputs satisfy the AIR
relation, except with probability ε₁ over β, γ, r and ε₂ over ζ, where

  ε₁ = ℓ_W·(6kn + (k − 1) + (3mk − 1))/|𝔼|,  ε₂ = ℓ_W·ℓ_Z·(7d_y − 13)/|𝔼|.

*Proof.* The roots are absorbed before the challenges that follow them, so
List(u_W, d_y − 1) is fixed before β, γ, r, and List(u_Z, d_y) before ζ.
The binding words and the blinders are absorbed first. The binding words
are 10 words that the sponge of `StirVerify` squeezes after absorbing every
item of the inner transcript that x(π) and y(π) depend on, the hints of STIR
included; the other words of these inputs are authenticated against roots
that the sponge absorbed before, or are constants (section
[The Deferred Checks](#the-deferred-checks)). So the inputs x_{j,t} are fixed
before β, γ, r, unless two inner transcripts with distinct inputs give the
same 10 words, or the prover finds a collision of Tip5. With Tip5 modeled as
a random oracle, as in section *From IOP to Non-Interactive Proof* of the
chapter Soundness, the first happens with probability at most Q²/|𝔽|¹⁰ for
a prover that makes Q hash evaluations, below the term 3(Q² + 1)/|𝔽|⁵ of
that section. The cells beyond the filled ones of each region count as 0 in
v whatever memory holds there, by the powers of r of step 4: a cell that
memory held but no transcript fixed could be chosen after r. The values of step 4 are
those of a witness W̃ ∈ List(u_W, d_y − 1) at ζ, of a witness
Z̃ = (z̃, s̃, …) ∈ List(u_Z, d_y) at ζ and ζω, and, by Lemma 2, of P.
Steps 2 to 4 hold for each W̃ ∈ List(u_W, d_y − 1) and any z̃, s̃, and Step 1
for each pair (W̃, Z̃); the union over the lists gives the factors ℓ_W and
ℓ_W·ℓ_Z.

*Step 1: the identities hold as polynomials.* Let F_C := C − t_C·Z_H, with
W̃, Z̃ and P in place of W, Z and P. Step 4 of the protocol checks
F_C(ζ) = 0. Each F_C has degree at most 7d_y − 13: in C_{z,1}, z̃(ωX) has
degree at most d_y − 1 and each of the 6 factors at most d_y − 2, as σ_w
has degree less than n < d_y − 2; every other term has a lower degree. If some F_C is not
the zero polynomial, then, by the Schwartz–Zippel lemma, F_C(ζ) = 0 with
probability at most (7d_y − 13)/|𝔼| over ζ. Otherwise every C vanishes on H,
since Z_H does.

*Step 2: the gates.* C_G vanishes on H, so G₀(x) + r·G₁(x) = 0 for every
x ∈ H. If G_j(x) ≠ 0 for some j and x, then this is a nonzero polynomial of
degree at most k − 1 in r, which vanishes with probability at most
(k − 1)/|𝔼|. Otherwise the gate equation of copy j holds in every row of
copy j, for both copies.

*Step 3: the wiring.* Write f_q for the value of W̃ at position q of the 3kn
positions, id_q for its label and π for the permutation of the copies, so
that the label in the permutation column at q is id_{π(q)}. Let
Num(x) := ∏_{j,w} (w_j(x) + β·7^{w+3j}·x + γ), the product of the factors
f_q + β·id_q + γ of the positions q of row x, and
Den(x) := ∏_{j,w} (w_j(x) + β·7^{3j}σ_w(x) + γ), that of the factors
f_q + β·id_{π(q)} + γ. C_{z,0} and C_{z,1} vanish on H, so z̃(1) = 1 and
z̃(ωx)·Den(x) = z̃(x)·Num(x) for every x ∈ H. If some factor of some Num(x)
is 0, which for fixed β happens for at most 3kn values of γ, the argument
stops; this has probability at most 3kn/|𝔼|. Otherwise, if z̃(x) ≠ 0, the
right side is not 0, so z̃(ωx) ≠ 0 and Den(x) ≠ 0; by induction from
z̃(1) = 1, z̃ and Den are not 0 on H. The product of the n equations then
gives ∏_q (f_q + β·id_q + γ) = ∏_q (f_q + β·id_{π(q)} + γ), since ωⁿ = 1.
Consider both sides as polynomials A, B in β and γ over 𝔼. If A = B, then,
since 𝔼[β, γ] has unique factorization and each factor is monic in γ, the
multisets {(id_q, f_q)} and {(id_{π(q)}, f_q)} are equal; as the labels are
distinct, the pair with label id_q is (id_q, f_q) on the left and
(id_q, f_{π⁻¹(q)}) on the right, so f is constant on the cycles of π. If
A ≠ B, then A − B is a nonzero polynomial of total degree at most 3kn, which
vanishes at (β, γ) with probability at most 3kn/|𝔼|. So, except with
probability 6kn/|𝔼|, each copy holds the same value at all positions of
each cycle.

*Step 4: the inputs.* C_{s,0}, C_{s,1} and C_{s,2} vanish on H, so
s̃(1) = 0, s̃ follows the step of s at ωⁱ for i < n − 1, and s̃(ω^{n−1}) = v,
since L₀ and L_{n−1} are 1 at 1 and at ω^{n−1}. q_in is 1 on rows 0 to m − 1
and 0 on rows m to n − 2, so, with f_{j,t} the value of copy j at the cell of
input t,

  s̃(ωᵐ) = Σ_{i<m} r^{3(m−1−i)}·Σ_j ψʲ·(r²f_{j,3(m−1−i)+2} + r·f_{j,3(m−1−i)+1} + f_{j,3(m−1−i)}) = Σ_j ψʲ·Σ_{t<3m} f_{j,t}·rᵗ,

and s̃(ω^{n−1}) = s̃(ωᵐ). By Step 3 and Lemma 1, f_{j,t} = 0 for
N_{κ_j} ≤ t < 3m; set x_{j,t} := 0 there. So

  0 = s̃(ω^{n−1}) − v = Σ_j Σ_{t<3m} (f_{j,t} − x_{j,t})·r^{3mj + t}.

The exponents 3mj + t are distinct for j < k and t < 3m, so, if
f_{j,t} ≠ x_{j,t} for some j and t, the right side is a nonzero polynomial in
r of degree less than 3mk, which vanishes with probability at most
(3mk − 1)/|𝔼|. Otherwise each copy holds its inputs at the input positions.

By Lemma 1, applied to each copy with Steps 2 to 4, both inputs satisfy the
AIR relation and the deferred relation. The terms of Steps 2 to 4 sum to the
numerator of ε₁. ∎

**Round-by-round.** Call a partial transcript of the protocol *doomed* if
some input fails the AIR relation and, after β, γ, r, no W̃ ∈ List(u_W, d_y − 1)
makes C_G, C_{z,0}, C_{z,1}, C_{s,0}, C_{s,1} and C_{s,2} vanish on H for any
z̃, s̃, and, after ζ, no pair (W̃, Z̃) of the two lists has F_C(ζ) = 0 for all
six C. Steps 2 to 4 bound the probability that β, γ, r lift the doom by ε₁.
Step 1 bounds that of ζ by ε₂: a pair whose six F_C are the zero polynomial
makes the six C vanish on H, which the doom after β, γ, r excludes. A
transcript that is doomed after ζ is rejected, or one of its obligations does
not hold at radius δ. So ε₁ and ε₂ are round-by-round errors, and, by section
*From IOP to Non-Interactive Proof* of the chapter Soundness, a prover that
makes Q hash evaluations succeeds with probability at most
Q·max(ε₁, ε₂) + 3(Q² + 1)/|𝔽|⁵. This needs, as the chapter Obligation
Soundness does, that the roots fix the committed words through its
extractor.

**Other padded heights.** The prover of V₂ chooses the padded height of its
proof. For a padded height other than 2¹⁸, the obligations are not direct, and
the proof of V₂ decides them at the radii δ_j of the obligation rounds, on the
domain of the obligations, of size 2²¹. Lemma 2 holds there: its condition
is the condition (1 − δ_j)|L| > B_j + 1 of the chapter Obligation Soundness,
with B_j = d_y. The theorem holds with δ_j in place of δ, and with the list
sizes at δ_j, which this page does not compute. A consumer of the claim of V₂
that needs the numbers below accepts only proofs of V₂ of padded height 2¹⁸.

**Numbers.** At the workload, |D| = 2²¹ and d_y = 2¹⁹, the length of
`stark.ldt(PLONK_PADDED_HEIGHT).initial_domain()` and
`stark.ldt_degree_bound` for the padded height 2¹⁸ of the harness; k = 2,
n = 2¹⁶ (`log2_n` of the harness), and
3m = 9,495, for the largest input of the keys of the harness, N_κ = 9,494 at
padded height 2²⁰ without a term; the other key, padded height 2¹⁸ with 2
groups of exponent 3, has N_κ = 9,073 (`print_circuit_sizes`). Then
6kn + (k − 1) + (3mk − 1) = 786,432 + 1 + 18,989 = 805,422 ≈ 2^19.62, and
7d_y − 13 = 3,670,003 ≈ 2^21.81. The obligations need STIR
(chapter Obligation Soundness). At padded height 2¹⁸, the optimization of the
chapter STIR Soundness in triton-vm's `soundness_doc.rs`,
`StirParams::optimal`, chooses η = 2⁻²⁰ in
the proven regime and η = 2^−4.10 in the conjectured one; the list sizes
below follow from the bounds of section [Lists](#soundness) with these
values, computed with the functions of that file. log₂ |𝔼| = 3·log₂ p = 192.00.

| Regime | log₂ ℓ_W | log₂ ℓ_Z | log₂ ε₁ | log₂ ε₂ |
| :--- | ---: | ---: | ---: | ---: |
| Proven | 18.00 | 19.00 | 18.00 + 19.62 − 192.00 = −154.38 | 18.00 + 19.00 + 21.81 − 192.00 = −133.19 |
| Conjectured | 19.06 | 19.06 | 19.06 + 19.62 − 192.00 = −153.32 | 19.06 + 19.06 + 21.81 − 192.00 = −132.07 |

In the proven regime, η = 2⁻²⁰ = 2/|D| leaves A = |D|/2 + 1 agreeing
points, so A² − |D|·B = |D|·(d_y − B + 1) + 1 and the bound of section
Lists is 2^18.00 for B = d_y − 1 and 2^19.00 for B = d_y. Each unit of
degree bound above d_y subtracts |D| from A² − |D|·B: at d_y + 1, the bound
is 2⁴⁰, and at d_y + 2 there is none. This is why no obligation has a degree
bound above d_y. In the
proven regime, ε₁ and ε₂ are below the round-by-round error of the proof of
V₂ at padded height 2¹⁸, 2^−84.00 (`eps_rbr` of `StirParams::optimal`).
In the conjectured regime, ε₂ is larger than the round-by-round error of
the proof of V₂ at padded height 2¹⁸, 2^−142.54, so ε₂ determines the
conjectured security of V₂ (open item 4).

## Completeness

The honest prover computes z by dividing by the factors
w + β·7^{3j}σ_w + γ, and fails if one of them is 0: for fixed β, at most 3kn
values of γ, so with probability at most 3kn/|𝔼|. `PlonkChecks` inverts
ζ − 1 and ζ − ω^{n−1}, which fails with probability at most 2/|𝔼|. The
obligations are well formed, as the chapter Obligation Soundness defines,
unless ζ or ζω lies in D: ζ ∈ 𝔽 has probability p/p³ = 1/p², and then the
proof of V₂ cannot be made. So the completeness error of the protocol is at
most (3kn + 2)/|𝔼| + 1/p² = 98,306/p³ + 1/p² < 2⁻¹²⁷.

## Zero-Knowledge

The inputs of V₂, and so the wires, are secret. The proof of V₂ reveals,
about the committed polynomials, the values of its obligations, which are
part of its claim, and, for direct obligations, the rows of the committed
words at its t₀ first-round queries (t₀ = 84 for the default parameters).
This section assumes that the proof of V₂ reveals nothing else about them;
the chapter Zero-Knowledge of triton-vm does not treat obligations yet.

**Blinding.** The prover adds to each wire, and to z and s, a multiple
b(X)·Z_H of Z_H, with b uniform among the polynomials of degree less than
172 ([`NUM_BLINDING_COEFFICIENTS`](prover::NUM_BLINDING_COEFFICIENTS)). This
leaves the values on H unchanged. At any 172 or fewer points outside H, the
values of b are uniform and independent, and Z_H is not 0 there, so the
values of the blinded polynomial are uniform and independent of its values
on H. The points revealed lie outside H: D = 7·⟨ω_D⟩ is a coset of a group
that contains H and does not contain 7, and ζ, ζω lie outside 𝔽 except with
probability 1/p², since ζω ∈ 𝔽 exactly when ζ ∈ 𝔽. The revealed values are
functions of the following values. A first-round query x opens the rows of
W and Z at x; the quotients there are functions of the wires at x and of z
and s at x and ωx. The obligations give W and Z at ζ and Z at ζω; the
quotients at ζω are functions of the wires at ζω and of z and s at ζω and
ζω². So a wire is revealed at most at the t₀ + 2 points x, ζ and ζω, and z
and s at most at the 2t₀ + 3 points x, ωx, ζ, ζω and ζω². The test
`blinding_covers_the_revealed_points_of_every_padded_height` checks
2t₀ + 3 < 172 for the parameters of every padded height, so each of z and s
keeps at least one coefficient of b that the revealed values do not
determine.

**Authentication paths.** The Merkle trees of W and Z are not salted, so the
authentication paths reveal the digests of rows that are not opened. As in
section *Zero-Knowledge IOP to Zero-Knowledge IP* of the chapter
Zero-Knowledge of triton-vm, a distinguisher learns a row from its digest
only if it hashes that row. At a row x that is not opened, z(x) is uniform
given the revealed values, by the coefficient of b that they leave free, so
each of Q hash evaluations matches one of the |D| rows of Z with probability
at most 1/|𝔼|, and the rows of Z leak with probability at most |D|·Q/|𝔼|.
The wires keep 172 − (t₀ + 2) free coefficients each, so the bound for W is
smaller.

**The quotients.** Each t_C at a revealed point y is C(y)/Z_H(y), a function
of the values of W, z and s at y and ωy, of P, of the challenges, and, for
t_{s,2}, of v. Without the blinders, the values s(ζ) and t_{s,2}(ζ) in the
claim would determine v, through C_{s,2}(ζ) = t_{s,2}(ζ)·Z_H(ζ), and v is a
function of the secret inputs. With them, v = v′ + r^{N′−1}·b₀ + r^{2N′−1}·b₁,
where v′ does not depend on b₀ and b₁. The prover draws b₀ and b₁ uniformly;
they enter only the wires, which the blinding covers, and the sponge, whose
outputs are independent of them when Tip5 is modeled as a random oracle
that a simulator programs. So, if r ≠ 0, which fails with probability
1/|𝔼|, v is uniform and independent of the other revealed values, and the challenges and the values
of W, z, s and P at the revealed points are as well; the values of the
quotients follow from them.

The obligations of the proof of V₂ that are not direct get obligation
rounds, which reveal their committed words at more points. This section
does not cover them.

## Agreement

This section extends the agreement of the verifiers (module
[`verifier`](super)) to a two-to-one verifier that uses this module.

V₂ᴾ is a Triton VM program that runs `StarkVerify` with `deferring_air` on
(c₀, π₀) with the address of record 0, and on (c₁, π₁) with the address of
record 1, then `PlonkChecks` on the two records, and halts. The records lie
in page 0, where neither run of `StarkVerify` writes anything but its
record.

1. **Completeness.** If R(c₀, π₀) and R(c₁, π₁) hold, then V₂ᴾ halts with
   the nondeterminism of both `StarkVerify` runs, followed by the
   nondeterminism of the PLONK proof that `prover::prove` computes from
   `AirInputs::of` of both pairs: the two roots as secret input, the values
   and the blinders in memory, and the witnesses of the obligations. It
   writes the obligations of these witnesses, which hold, except with the
   completeness error of section [Completeness](#completeness).
2. **Soundness.** Suppose V₂ᴾ halts on (c₀, π₀, c₁, π₁) with any value of
   `NonDeterminism`, and the three obligations it writes hold at radius δ.
   Then R(c₀, π′₀) and R(c₁, π′₁) hold for some π′₀ ≃ π₀ and π′₁ ≃ π₁,
   except with the probability Q·max(ε₁, ε₂) of section
   [Soundness](#soundness), of a collision of Tip5, and of ε_ND for each run
   of `StarkVerify`.

*Proof.* Completeness: by the completeness of `StarkVerify`, each run
writes the record that `AirInputs::of` computes, which the test of section
[The Relation](#the-relation) checks; the AIR relations hold, since the Rust
verifier checks them; so the PLONK proof passes `PlonkChecks`, by section
[The Protocol](#the-protocol), except where section
[Completeness](#completeness) says. Soundness: `StarkVerify` with
`deferring_air` differs from `StarkVerify` in the check C5, which it does not
perform, and in the checks of the deferred relation: the checks of
`StirVerify` after γ, and the comparison of each DEEP value with the revealed
value; in their place it writes the record. By Lemma 1 and the theorem of
section [Soundness](#soundness), the deferred relation holds for y(π_j),
whose equations are these checks, except with probability Q·max(ε₁, ε₂).
The rows of the agreement other than C5 hold unchanged, so, by the proof of agreement of
module `verifier`, the Rust verifier performs every check other than C5 on
(c_j, π′_j) for some π′_j ≃ π_j and accepts. The words of record j are
computed by the pieces that row C5 and the rows of the transcript name for the
Rust verifier's values: the pointers to the out-of-domain rows, which the
proof iterator reads as the Rust verifier reads them; the binding weights,
the weights μ, ν, γ of row 10 of the transcript; the challenges, which `NewGenericDynClaim` computes as
`Challenges::new` does; the quotient weight κ of row 6 of the transcript;
the inverses of the zerofiers, which `ZerofiersInverse`, the piece that
`DivideOutZerofiers` calls in C5, computes; and Q, which the calls of
`HornerEvaluation` of C5 compute. So record j holds x(π′_j) = x(π_j), since
the items that x depends on are not authentication structures. By the
theorem of section [Soundness](#soundness), the AIR relation holds for
x(π_j), except with probability Q·max(ε₁, ε₂), so C5 holds, and the Rust
verifier accepts (c_j, π′_j). ∎

## Open Items

1. The chapter Zero-Knowledge of triton-vm does not treat obligations; the
   zero-knowledge of the proof of V₂ assumes that it reveals the committed
   words of a direct obligation only at its first-round queries.
2. Obligations that are not direct reveal more points (section
   [Zero-Knowledge](#zero-knowledge)).
3. That neither run of `StarkVerify` writes to page 0 outside its record is
   assumed, as item 4 of the open items of module `verifier` assumes about
   memory in general. So is that the out-of-domain rows of proof 0, which
   `PlonkChecks` reads through the pointers of record 0, do not overlap
   record 1: a proof of more than 3·2³⁰ words would reach it.
4. In the conjectured regime, ε₂ is larger than the round-by-round error of
   the proof of V₂ (section [Soundness](#soundness)). Checking the identities
   at a second point ζ′ would square the factor (7d_y − 13)/|𝔼|, at the cost
   of the values and obligations at ζ′ and ζ′ω.
5. The chapter Obligation Soundness requires η > 2/|D|. At padded height
   2¹⁸, the proven regime has η = 2/|D|. The chapter uses the requirement
   for δ < 1 − √ρ, which holds for η > √ρ − √ρ₋, and √ρ − √ρ₋ < 2/|D|.
6. The harness sizes the domain of the obligations for a proof of V₂ of
   padded height 2¹⁸ (`PLONK_PADDED_HEIGHT`), as a local change; the
   numbers of section [Soundness](#soundness) are those of 2¹⁸. The table
   of roots of the harness has the pairs of equal keys of the recursion chain only.
