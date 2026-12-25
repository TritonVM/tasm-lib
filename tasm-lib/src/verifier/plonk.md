# A PLONK Proof of Two AIR Relations

This module defines a proof that the AIR relations of two proofs of Triton VM
hold, the checks of that proof in tasm, and its prover in Rust. A two-to-one
verifier V₂ that verifies two proofs uses it in place of checking each AIR
relation itself: it runs [`StarkVerify`](super::stark_verify::StarkVerify)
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
- n = 2¹⁴, H = ⟨ω⟩ is the subgroup of 𝔽^× of order n, and
  Z_H := Xⁿ − 1 its vanishing polynomial.
- L₀ and L_{n−1} are the Lagrange polynomials of H at 1 and at ω^{n−1}:
  L₀ = Z_H/(n(X − 1)) and L_{n−1} = ω^{n−1} Z_H/(n(X − ω^{n−1})).
- D, d_y, δ and ℓ are the domain of the low-degree test, the degree bound of
  its code, the radius and the list size of the proof of V₂, as in the
  chapter Obligation Soundness of triton-vm.

## The Relation

Let π be a proof of Triton VM for a claim c. The *input* x(π) of π is the
list of the following 1,033 elements of 𝔼, in this order, as the Rust
verifier `Verifier::verify` computes them from c and π:

1. the out-of-domain main row and auxiliary row at the out-of-domain point z,
   and those at z·g for the generator g of the trace domain, 385 + 96 + 385 + 96
   elements;
2. the challenges, `Challenges::COUNT` = 65 elements;
3. the quotient weight α;
4. the inverses of the four zerofiers at z: initial, consistency, transition
   and terminal;
5. the out-of-domain value Q of the quotient, which the verifier computes from
   the out-of-domain quotient segments.

The *AIR relation* holds for x if

  Σ_{i < 625} αⁱ · C_i(rows, challenges) · Z⁻¹_{type(i)} = Q,

where C_0, …, C_624 are the constraints of the AIR after degree lowering, in
the order of `MasterAuxTable`'s evaluation functions (initial, consistency,
transition, terminal), and Z⁻¹_{type(i)} is the inverse zerofier of the type
of C_i. This is the equation that `Verifier::verify` checks after it reads the
out-of-domain quotient segments, row C5 of the agreement of the verifiers
(module [`verifier`](super)).

[`AirInputs::of`](air_inputs::AirInputs::of) computes x(π) from c and π by
replaying the transcript of the Rust verifier, together with the *binding
weights* of π: the three weights that the Rust verifier samples right after
it absorbs the out-of-domain quotient segments.

**The record.** A `StarkVerify` with `deferring_air` performs every check of
`StarkVerify` except the AIR relation. In its place, it writes a *record* to
an address that it takes as an argument, with the layout of
[`air_inputs::record`]: four pointers to the out-of-domain rows of x(π) in the
memory of the proof, the 9 words of the binding weights followed by a 0, and
the elements 2 to 5 of x(π). The test
`deferring_verifier_records_the_inputs_of_the_air_relation` of `stark_verify`
checks that the record equals what `AirInputs::of` computes, and that the
AIR relation holds for x(π), for a proof without and a proof with
obligations.

## The Circuit

[`prover::Circuit`] is an arithmetic circuit 𝒞 over 𝔼 with inputs
x₀, …, x_{N′−1}, N′ = 1,034: the input of the AIR relation followed by one
more element, the *blinder*. No gate reads the blinder; section
[Zero-Knowledge](#zero-knowledge) explains its role. Its rows are numbered
0 to n − 1, and each row has three wires a, b, c and the five gate selectors
q_M, q_L, q_R, q_O, q_C in 𝔽, which impose the *gate equation*

  q_M·a·b + q_L·a + q_R·b + q_O·c + q_C = 0.

**Input rows.** Rows 0 to m − 1, m := ⌈N′/3⌉ = 345, hold the inputs: input
t sits in row m − 1 − ⌊t/3⌋, in wire c if t mod 3 = 0, b if t mod 3 = 1, and a
if t mod 3 = 2. Their gate selectors are 0. The one cell of these rows beyond
the input, t = 1,034, holds a variable that a gate sets to 0 (below).

**Gates.** 𝒞 is compiled from triton-vm's `AIR_CIRCUIT`, a list of nodes in
static single-assignment form: columns of the four out-of-domain rows,
challenges, constants in 𝔽, and sums and products of earlier nodes. Each
node becomes an *affine form* κ·v + c, with κ, c ∈ 𝔽 and v a variable or
absent. A column or a challenge is the form 1·x_t + 0 for its input t. A sum
or a product with a constant, or a sum of two forms of the same variable,
gives a new form and no gate. A sum of two forms of distinct variables, and
a product of two forms that both have a variable, give one gate, whose wire c
is a new variable and has q_O = −1. Then come, for each of the four types T
of constraints, Horner's rule at α over the constraints of type T, two gates
per constraint, a product with the inverse zerofier of T and one with
α^{s_T}, where s_T is the index of the first constraint of type T, and their
sum minus Q. The last two gates are q_L = κ, q_C = c on the variable of the
result κ·v + c, which states that the AIR relation holds, and q_L = 1 on a
variable *zero*, which states that zero = 0. The test
`gates_and_wiring_hold_on_random_inputs_that_satisfy_nothing` prints the
size: 345 input rows and 7,947 gates, 8,292 of the n = 16,384 rows. The
remaining rows have all selectors 0.

**Wiring.** A *position* is a pair (w, i) of a wire w ∈ {a, b, c} and a row
i. Each position holds at most one variable, and the positions of each
variable form a *cycle* of the permutation σ of the 3n positions; a position
without a variable is a fixed point. The *label* of position (w, i) is
7^w·ωⁱ, with w = 0, 1, 2 for a, b, c. The fixed column σ_w holds at row i the
label of σ(w, i).

**The fixed tuple** P is the nine columns q_M, q_L, q_R, q_O, q_C, q_in, σ_a,
σ_b, σ_c, interpolated over H, where q_in is 1 on the input rows and 0
elsewhere. [`prover::fixed_root`] commits to it.

**Copies.** The k copies of 𝒞 lie side by side: copy j has its own wires
a_j, b_j, c_j on the same n rows, and all copies share P. The label of
position (w, i) of copy j is 7^{w+3j}·ωⁱ; its permutation column is
7^{3j}·σ_w. The 3k = 6 elements 7^{w+3j} lie in distinct cosets of H: 7
generates 𝔽^×, so 7^e ∈ H only if (p − 1)/n divides e, and 0 < |e − e′| < 6
for any two of them. So all 3kn labels are distinct.

**Lemma 1 (circuit).** Suppose the wires of copy j satisfy the gate equation
in every row, and hold the same value at all positions of each cycle. Then
the inputs of copy j, its values at the input positions, satisfy the AIR
relation, and its cell t = 1,034 is 0.

*Proof.* Each gate with q_O = −1 sets its variable to the value of a node of
`AIR_CIRCUIT` as an affine form of earlier variables, so by induction over
the gates each variable takes the value of its form, given the inputs. The
gate of the result then states that the left side of the AIR relation minus
Q is 0, and the gate of zero states that zero = 0; the cell t = 1,034 lies in
the cycle of zero. ∎

## The Protocol

The prover [`prover::prove`] and the verifier `PlonkChecks` share one Tip5
sponge, which `PlonkChecks` initializes after both runs of `StarkVerify`.
The blinders b₀, b₁ ∈ 𝔼 are the elements at offset
[`record::BLINDER`](air_inputs::record::BLINDER) of the two records, which
the prover supplies in memory.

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
     s(ωx) = s(x) + q_in(x)·((r³ − 1)·s(x) + Σ_j ρʲ·(r²a_j(x) + r·b_j(x) + c_j(x))),
     with ρ := r^{N′}.
   - The *constraint polynomials* are C_G := Σ_j rʲ·G_j with
     G_j := q_M a_j b_j + q_L a_j + q_R b_j + q_O c_j + q_C;
     C_{z,0} := L₀·(z − 1); C_{z,1} the difference of the two sides of the
     step of z; C_{s,0} := L₀·s; C_{s,1} := (X − ω^{n−1}) times the
     difference of the two sides of the step of s; C_{s,2} := L_{n−1}·(s − v),
     with v defined in step 4. Each t_C is C/Z_H.
4. The prover sends the values of W, Z and P at ζ and of Z at ζω, in memory.
   The verifier computes

     v := Σ_j ρʲ · Σ_{t < N′} x_{j,t}·rᵗ,

   where x_{j,t} is input t of copy j as the record of inner proof j gives
   it, by Horner's rule over the inputs of copy 1 and then of copy 0, and it
   checks C(ζ) = t_C(ζ)·Z_H(ζ) for the six constraint polynomials, with the
   values of step 4 in place of the polynomials (error 720).
5. The verifier writes three obligations with `write_pcs`: W at ζ, Z at ζ
   and ζω, and P at ζ, with the values of step 4, the root of P that is a
   constant of `PlonkChecks`, and the degree bound d_y + m for m points. The
   domain of the obligations is that of the low-degree test of a proof of V₂
   of a fixed padded height, a parameter of `PlonkChecks`; for proofs of that
   padded height, the obligations are direct.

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
obligation at its points and agrees with the committed words on a large set.
The number of witnesses of an obligation at radius δ′ is at most the list
size of its code, by the Johnson bound; write ℓ_W and ℓ_Z for those of W and
Z, both at most the list size ℓ of the chapter Soundness for direct
obligations.

**Lemma 2 (fixed tuple).** If the obligation of P holds at a radius δ′ with
(1 − δ′)·|D| > d_y + 1, then its only witness is P.

*Proof.* The root of P commits to the codewords of P on D, unless the prover
has found a collision of Tip5. A witness P̃ of degree less than d_y + 1
agrees with these codewords, and so with P, on at least (1 − δ′)·|D| > d_y + 1
points of D, more than its degree and that of P. So P̃ = P. ∎

For direct obligations, δ′ = δ. In the proven regime 1 − δ ≥ √ρ > ρ, and in
the conjectured regime 1 − δ = ρ + η with η > 2/|D|, so (1 − δ)·|D| > ρ|D| + 1
= d_y + 1 in both.

**Theorem.** Suppose V₂ halts, its three obligations hold at radius δ, and
the prover has found no collision of Tip5. Fix the witnesses W̃ of W and Z̃
of Z that the prover's values are values of. Then both inputs satisfy the AIR
relation, except with probability ε₁ over β, γ, r and ε₂ over ζ, where

  ε₁ = ℓ_W·(9kn + (k − 1) + (kN′ − 1))/|𝔼|,  ε₂ = ℓ_W·ℓ_Z·(7d_y + 1)/|𝔼|.

*Proof.* The roots are absorbed before the challenges that follow them, so
the sets of witnesses of W and Z are fixed before β, γ, r and before ζ,
respectively. The binding weights and the blinders are absorbed first; the
binding weights are a function of the transcript of the inner verifier, of
which x(π) is a function, so the inputs x_{j,t} are fixed before β, γ, r,
unless two inner transcripts give the same binding weights, a collision of
Tip5. The bounds below hold for each witness, and the union over the
witnesses gives the factors ℓ_W and ℓ_W·ℓ_Z.

*Step 1: the identities hold as polynomials.* Let F_C := C − t_C·Z_H, with
W̃, Z̃ and P in place of W, Z and P. Step 4 of the protocol checks
F_C(ζ) = 0. Each F_C has degree at most 7d_y + 1: in C_{z,1}, z̃(ωX) has
degree at most d_y + 1 (degree bound d_y + 2), each of the 6 factors at most
d_y, and σ_w degree less than n ≤ d_y; every other term has a lower degree.
If some F_C is not the zero polynomial, then, by the Schwartz–Zippel lemma,
F_C(ζ) = 0 with probability at most (7d_y + 1)/|𝔼| over ζ. Otherwise every C
vanishes on H, since Z_H does.

*Step 2: the gates.* C_G vanishes on H, so G₀(x) + r·G₁(x) = 0 for every
x ∈ H. If G_j(x) ≠ 0 for some j and x, then this is a nonzero polynomial of
degree at most k − 1 in r, which vanishes with probability at most
(k − 1)/|𝔼|. Otherwise the gate equation holds in every row of both copies.

*Step 3: the wiring.* Write f_q for the value of W̃ at position q of the 3kn
positions, id_q for its label and π for the permutation of the copies, so
that the label in the permutation column at q is id_{π(q)}. C_{z,0} and
C_{z,1} vanish on H, so z̃(1) = 1 and z̃(ωx)·Den(x) = z̃(x)·Num(x) for every
x ∈ H, where Num(x) and Den(x) are the two products. If some factor
f_q + β·id_q + γ or f_q + β·id_{π(q)} + γ is 0, which for fixed β happens for
at most 2·3kn values of γ, the argument stops; this has probability at most
6kn/|𝔼|. Otherwise z̃(ωⁱ) ≠ 0 for all i, by induction from z̃(1) = 1, and the
product of the n equations gives ∏_q (f_q + β·id_q + γ) = ∏_q (f_q + β·id_{π(q)} + γ),
since ωⁿ = 1. Consider both sides as polynomials A, B in β and γ over 𝔼. If
A = B, then, since 𝔼[β, γ] has unique factorization and each factor is
monic in γ, the multisets {(id_q, f_q)} and {(id_{π(q)}, f_q)} are equal; as
the labels are distinct, the pair with label id_q is (id_q, f_q) on the left
and (id_q, f_{π⁻¹(q)}) on the right, so f is constant on the cycles of π. If
A ≠ B, then A − B is a nonzero polynomial of total degree at most 3kn, which
vanishes at (β, γ) with probability at most 3kn/|𝔼|. So, except with
probability 9kn/|𝔼|, each copy holds the same value at all positions of
each cycle.

*Step 4: the inputs.* C_{s,0}, C_{s,1} and C_{s,2} vanish on H, so
s̃(1) = 0, s̃ follows the step of s at ωⁱ for i < n − 1, and s̃(ω^{n−1}) = v,
since L₀ and L_{n−1} are 1 at 1 and at ω^{n−1}. q_in is 1 on rows 0 to m − 1
and 0 on rows m to n − 2, so, with f_{j,t} the value of copy j at the cell of
input t,

  s̃(ωᵐ) = Σ_{i<m} r^{3(m−1−i)}·Σ_j ρʲ·(r²f_{j,3(m−1−i)+2} + r·f_{j,3(m−1−i)+1} + f_{j,3(m−1−i)}) = Σ_j ρʲ·Σ_{t<3m} f_{j,t}·rᵗ,

and s̃(ω^{n−1}) = s̃(ωᵐ). By Step 3 and Lemma 1, f_{j,1034} = 0. So

  0 = s̃(ω^{n−1}) − v = Σ_j Σ_{t<N′} (f_{j,t} − x_{j,t})·r^{N′j + t}.

The exponents N′j + t are distinct for j < k and t < N′, so, if f_{j,t} ≠ x_{j,t}
for some j and t, the right side is a nonzero polynomial in r of degree less
than kN′, which vanishes with probability at most (kN′ − 1)/|𝔼|. Otherwise
each copy holds its inputs at the input positions.

By Lemma 1, applied to each copy with Steps 2 to 4, both inputs satisfy the
AIR relation. The terms of Steps 2 to 4 sum to the numerator of ε₁. ∎

**Numbers.** At the workload, |D| = 2²², d_y = 2²⁰, k = 2, n = 2¹⁴ and
N′ = 1,034. Then 9kn + (k − 1) + (kN′ − 1) = 294,912 + 1 + 2,067 = 296,980
≈ 2^18.18, and 7d_y + 1 = 7,340,033 ≈ 2^22.81. The list size at padded height
2¹⁹, computed by `Params::optimal` of triton-vm's `soundness_doc.rs` for
that padded height, is log₂ ℓ = 20.00 in the proven regime (20.10 for the
implemented FRI variant) and 18.80 in the conjectured regime (19.40). With
log₂ |𝔼| = 192.00 and the larger values:

| Regime | log₂ ε₁ | log₂ ε₂ |
| :--- | ---: | ---: |
| Proven, log₂ ℓ = 20.10 | 20.10 + 18.18 − 192.00 = −153.72 | 2·20.10 + 22.81 − 192.00 = −128.99 |
| Conjectured, log₂ ℓ = 19.40 | 19.40 + 18.18 − 192.00 = −154.42 | 2·19.40 + 22.81 − 192.00 = −130.39 |

Both are round-by-round errors of the protocol: ε₁ of the message β, γ, r
and ε₂ of ζ. Fiat-Shamir turns them into an error of
Q·max(ε₁, ε₂) for a prover that makes Q hash evaluations, by the argument
of section *From IOP to Non-Interactive Proof* of the chapter Soundness;
the term 3·(Q² + 1)/|𝔽|⁵ for collisions of Tip5 there covers the collisions
above. ε₂ lies below the round-by-round error of the proof of V₂, 2⁻⁸⁴ in the
proven regime and 2^−141.04 in the conjectured one at N = 2²¹, by the table
of that chapter.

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
171 ([`NUM_BLINDING_COEFFICIENTS`](prover::NUM_BLINDING_COEFFICIENTS)). This
leaves the values on H unchanged. At any 171 or fewer points outside H, the
values of b are uniform and independent, and Z_H is not 0 there, so the
values of the blinded polynomial are uniform and independent of its values
on H. The points revealed lie outside H: D = 7·⟨ω_D⟩ is a coset of a group
that contains H and does not contain 7, and ζ, ζω lie outside 𝔽 except with
probability 2/p². A wire is revealed at the t₀ queries x and at ζ, at most
t₀ + 1 points. The accumulators enter the quotients at x and ωx, so they
are determined at most at the 2t₀ + 2 points x, ωx, ζ and ζω. The test
`blinding_covers_the_revealed_points_of_every_padded_height` checks
2t₀ + 2 ≤ 171 for the parameters of every padded height.

**The quotients.** Each t_C at a revealed point y is C(y)/Z_H(y), a function
of the values of W, z and s at y and ωy, of P, of the challenges, and, for
t_{s,2}, of v. Without the blinders, the values s(ζ) and t_{s,2}(ζ) in the
claim would determine v, through C_{s,2}(ζ) = t_{s,2}(ζ)·Z_H(ζ), and v is a
function of the secret inputs. With them, v = v′ + r^{N′−1}·b₀ + r^{2N′−1}·b₁,
where v′ does not depend on b₀ and b₁. The prover draws b₀ and b₁ uniformly;
they enter only the wires, which the blinding covers, and the sponge, whose
outputs the random oracle makes independent of them. So v is uniform and
independent of the other revealed values, and the challenges and the values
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
   except with the probabilities of the theorem of section
   [Soundness](#soundness), of a collision of Tip5, and of ε_ND for each run
   of `StarkVerify`.

*Proof.* Completeness: by the completeness of `StarkVerify`, each run
writes the record that `AirInputs::of` computes, which the test of section
[The Relation](#the-relation) checks; the AIR relations hold, since the Rust
verifier checks them; so the PLONK proof passes `PlonkChecks`, by section
[The Protocol](#the-protocol), except where section
[Completeness](#completeness) says. Soundness: `StarkVerify` with
`deferring_air` differs from `StarkVerify` only in the check C5, which it
replaces by writing the record. By the proof of agreement of module
`verifier`, read without C5, the Rust verifier without C5 accepts (c_j, π′_j),
and record j holds x(π′_j) = x(π_j), since the items that x depends on are
not authentication structures. By the theorem of section
[Soundness](#soundness), the AIR relation holds for x(π_j), so C5 holds, and
the Rust verifier accepts (c_j, π′_j). ∎

## Open Items

1. The chapter Zero-Knowledge of triton-vm does not treat obligations; the
   zero-knowledge of the proof of V₂ assumes that it reveals the committed
   words of a direct obligation only at its first-round queries.
2. Obligations that are not direct reveal more points (section
   [Zero-Knowledge](#zero-knowledge)).
3. That neither run of `StarkVerify` writes to page 0 outside its record is
   assumed, as item 4 of the open items of module `verifier` assumes about
   memory in general.
