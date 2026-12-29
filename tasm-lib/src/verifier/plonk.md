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
- K = 2 is the number of copies, one per inner proof. 𝗄 is the folding
  factor of STIR, as in the agreement of module [`verifier`](super).
- n = 2¹⁶, H = ⟨ω⟩ is the subgroup of 𝔽^× of order n, and
  Z_H := Xⁿ − 1 its vanishing polynomial.
- L₀ and L_{n−1} are the Lagrange polynomials of H at 1 and at ω^{n−1}:
  L₀ = Z_H/(n(X − 1)) and L_{n−1} = ω^{n−1} Z_H/(n(X − ω^{n−1})).
- D, d_y and δ are the domain of the low-degree test of a proof of V₂ of
  padded height 2¹⁸, the degree bound of its code and its radius, as in the
  chapter Obligation Soundness of triton-vm; ρ := d_y/|D| = 1/4 is the rate
  of that code. `PlonkChecks` fixes D and d_y (`log2_domain_length`,
  `domain_offset`, `degree_bound_dy`) whatever the padded height of the
  proof of V₂; section [Soundness](#soundness) treats other padded heights.
- 𝒬 is the number of evaluations of Tip5 that a prover makes, plus the
  2|D| − 1 of each tree of P whose root `PlonkChecks` holds (two at the
  harness), as the chapter Obligation Soundness counts them; Q is the
  out-of-domain value of the quotient of section
  [The Relation](#the-relation).
- γ is the challenge of the PLONK proof (section [The Protocol](#the-protocol));
  γ_S is the point γ that `StirVerify` samples after its last challenge.
  Likewise, A_S, M_S and H_S are the answer polynomial, the polynomial M and
  the polynomial H of the hints of `StirVerify`, which section
  [The Deferred Checks](#the-deferred-checks) reads; A without subscript is
  the agreement count of section [Soundness](#soundness).

## The Relation

Let π be a proof of Triton VM for a claim c. The *input* x(π) of π is the
list of the following 1,035 elements of 𝔼, in this order, as the Rust
verifier `Verifier::verify` computes them from c and π:

1. the out-of-domain main row and auxiliary row at the out-of-domain point ξ,
   and those at ξ·g for the generator g of the trace domain, 387 + 95 + 387 + 95
   elements;
2. the challenges, `Challenges::COUNT` = 65 elements;
3. the quotient weight α;
4. the inverses of the four zerofiers at ξ: initial, consistency, transition
   and terminal;
5. the out-of-domain value Q of the quotient, which the verifier computes from
   the out-of-domain quotient segments.

These are 2·387 + 2·95 + 65 + 1 + 4 + 1 = 1,035 elements, for the
`MasterMainTable::NUM_COLUMNS` = 387 main and `MasterAuxTable::NUM_COLUMNS` =
95 auxiliary columns ([`air_inputs::NUM_INPUTS`]); the test
`deferred::tests::print_circuit_sizes` prints these counts and the number
`MasterAuxTable::NUM_CONSTRAINTS` = 613 of constraints.

The *AIR relation* holds for x if

  Σ_{i < 613} αⁱ · C_i(rows, challenges) · Z⁻¹_{type(i)} = Q,

where C_0, …, C_612 are the constraints of the AIR after degree lowering, in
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
which the sponge of `StirVerify` squeezes after it samples its point γ_S;
the elements 2 to 5 of x(π); one element that `StarkVerify` does not write,
the blinder of section [The Protocol](#the-protocol), at offset
[`record::BLINDER`](air_inputs::record::BLINDER), which the prover of the
PLONK proof supplies; the *key* of π; the list of the *regions* of the
deferred checks, each as its kind, its number of cells, its number of filled
cells and its address; and, at offset
[`record::SCALARS`](air_inputs::record::SCALARS), the cells of the first
region, the scalars of section [The Deferred Checks](#the-deferred-checks),
at most [`record::MAX_SCALARS`](air_inputs::record::MAX_SCALARS) elements
of 𝔼. The test
`deferring_verifier_records_the_inputs_of_the_air_relation` of `stark_verify`
checks that the elements of x(π) in the record, read through its pointers
and its tail, are those of `AirInputs::inputs`, and that the AIR relation
holds for x(π), for a proof without and a proof with obligations. It does
not compare the binding words: the field `binding` of `AirInputs` holds the
three weights that the Rust verifier samples after the out-of-domain
quotient segments, which are not the binding words of the record.

## The Deferred Checks

The DEEP value of a first-round query x includes a *term* for the
obligations of the claim of π: a sum over the *columns* of the obligations,
direct obligations and the words g of obligation rounds, each with its
points. The *exponent* e of a column is the number of terms of the factor
G(t, e) := 1 + t + … + t^{e−1} of its degree correction DegCor (chapter
Obligation Soundness), evaluated at t = ψx for the challenge ψ of the
column: e − 1 is the amount of the correction, so e = 1 for a column whose
degree needs no correction, and e = 3 for a correction by 2. The *groups* of the
term are the distinct points among the points of all columns; a group
collects the columns' points equal to one point p_g. The *form* of the term
is none, if the claim has no obligations, or the pair (g, e) of the number
g of groups and the exponent e, if every column has e = 1, or if every
column is direct with the same e ∈ {2, 3}; it is supported if, moreover,
g ≤ 3 and the columns have fewer than 2¹⁶ points in all
(`MAX_GROUPED_POINTS`, `kappas` in `obligations.rs`). `StarkVerify` with
`deferring_air` fails with error 711 on an unsupported term
(`term_scalars_of_claim`). The *key* of π is the pair of its log₂ padded
height and the form of its term. The key fixes the parameters of
STIR for π and so the [`Shape`](deferred::Shape) of the deferred checks: the
kind and the number of cells of every region.

A region is a range of memory; its *cells* are its words, for a region of
words, or its elements of 𝔼, for a region of elements of 𝔼, and a word w is
the cell w ∈ 𝔽 ⊂ 𝔼. Of the cells of a region, the verifier fills a prefix;
the cells beyond it count as 0, whatever memory holds there. The *deferred
input* y(π) is the list of the cells of all regions, the cells beyond the
filled prefix taken as 0, in the order of `Shape::regions`:

- the scalars of [`deferred::scalar`], one region: the element
  (0, 1, 0) of 𝔼, the generator of 𝔼 over 𝔽 (`E`),
  γ_S, the out-of-domain points, the batched out-of-domain values, the DEEP
  weights, the challenge ψ of the direct columns if the term has e ∈ {2, 3}, and 0
  otherwise
  (`PSI_TERM`), the points −p_g of the groups of the term, then 0 up to 3
  groups, and the folding randomness and round scalars of STIR;
- per call c of the query processing of STIR, with t_c in-domain queries:
  the t_c revealed leaves, each its size indicator, its length and its 3𝗄
  words, and the t_c leaf records, each of
  [`LEAF_RECORD`](deferred::LEAF_RECORD) words, two regions of words; and,
  for every call but the first, the quotient values of the 𝗄 points of each
  of the t_c leaves, a third region;
- per full round, the coefficients of the answer polynomial A_S, those of
  M_S, and the out-of-domain points and answers, three regions;
- the coefficients of the final polynomial and those of H_S, two regions;
- three regions over all t₀ first-round queries: per query, the batched
  opened rows, 3 words, and the point x of the query; the 5 quotient-segment
  values; and the revealed value, 3 words, and its index;
- the array of each group of the term, over all t₀ first-round queries.

The *deferred relation* holds for y(π) if the equations that
[`deferred::gates`](deferred) builds hold. They are the checks that
`StirVerify` performs after it samples γ_S, errors 689 and 686, and the
comparison of the DEEP value with the revealed value that the main loop of
`StarkVerify` performs per query, errors 230 to 232, including the term of
the obligations. Section [Agreement](#agreement) matches the gates with these
checks.

A leaf slot of call c holds a leaf and its leaf record: the root x of the
leaf, y := x^𝗄, (x/ν)^{|G_c|+1} for a root ν of unity of order 𝗄 and the
number |G_c| of points of the quotient set G_c of full round c (0 in the
first call), a flag, and 0. The leaf slots of call c beyond its number of distinct folded indices are 0,
the flag included. In such a slot, the flagged inverses, of y in every call
and of x and of γ_S^𝗄 − y after the first call, are 0 by a gate, and the gate
of N multiplies A_S(γ_S), or, in the final call, the final polynomial at
γ_S, by the flag. The divisions of the slot are then:

- in the first call, the fold divides by α_c − 0, for the folding
  randomness α_c of call c;
- after the first call, the fold divides, for 0 ≤ l < 𝗄, by
  (a − ν^l)(1 − υ·ν^l), with a = α_c·x⁻¹ = 0 for the flagged inverse
  x⁻¹ = 0 and υ = ψ·x = 0 for the round scalar ψ, so by −ν^l ≠ 0; and the
  terms of W divide by γ_S − 0;
- in every call, the term of N divides by γ_S − 0.

γ_S and α_c are nonzero for every cell that the verifier writes:
`sample_gamma` of `StirVerify` samples γ_S again until γ_S^𝗄 ∉ 𝔽, so
γ_S ≠ 0, and `SampleScalarOutsideBaseField` samples α_c ∉ 𝔽. So the slot
adds 0 to the sums of the call and the factor 1 to its product. Every other
division is by a value with an inverse, `x·i = 1`, which `StirVerify` and
`StarkVerify` require too.

The test `deferred_checks_hold_in_the_circuit` of `stark_verify` runs the
verifier on a proof without obligations and on proofs with terms of
exponents 1, 2 and 3. It checks that the deferred relation holds for the
cells the verifier writes. It then adds 1 to single cells and checks that
some gate fails: for every scalar except γ_S, at which the identities of
STIR hold for honest cells for every value, and except the slots of the term
that the key does not use; for the first cell of every region after the
scalars, after
the size indicator and the length in a region of leaves; and for the first
word of the first leaf. It does not change the other cells.

Every cell is of one of four classes: written by the verifier from earlier
values; a word of the proof that the verifier authenticates against a root
it absorbed, such as a revealed leaf; a word that the verifier asserts to be
a constant, such as the size indicator of a leaf; or a word that the sponge
absorbs. The last class holds the coefficients of A_S, M_S and H_S and the
quotient values of the leaves, which `StirVerify` reads from the stream of
the proof hints and absorbs (`absorb_loop` in `finish_deferred`) before it
samples γ_S and squeezes the binding words, and the out-of-domain answers
and the final polynomial, items of the proof that the transcript absorbs.
So y(π) is a function of the items that the sponge absorbs before the
squeeze of the binding words and of the words that the absorbed roots fix,
as x(π) is. So is the part of the record that `PlonkChecks`
reads besides the cells. The key is written as the word
[`key_code`](air_inputs::key_code): 16 times the log₂ padded height, an item
of the proof, plus 4g + e for the form of the term, which `ObligationRounds` computes
from the obligations of the claim. The number of regions and the kind and
the number of cells of each are functions of the key and the STIR parameters
that `DeriveStirFromStark` computes from the padded height. The number of
filled cells of a region is a parameter, or the number of distinct folded
indices or of quotient points of a call, which the sampled indices and
out-of-domain points fix, or the length of the final polynomial, an item of
the proof. The addresses of the regions select the memory that holds the
cells, and the cells are fixed as above.

`PlonkChecks` reads the descriptors of the regions from the record, not from
`Shape::new(key)`. The descriptors are not input of the prover: the tasm code
of the verifier writes them. Paragraph *The regions of the record* of
section [Agreement](#agreement) shows from that code that, for every proof
that the verifier accepts, they are the regions of `Shape::new(key)` for the
key of the record, in kind, number of cells and order, with at most as many
filled cells as cells.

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

**Input rows.** Rows 0 to m − 1 hold the inputs, for the number m of
`PlonkChecks::num_input_rows`, which is the same for all keys in the table of
`PlonkChecks` and satisfies 3m ≥ N_κ for each of them (`Circuit::with_shape`
asserts it; the harness sets m := ⌈max_κ N_κ/3⌉ over its keys, see below):
input t sits in row
m − 1 − ⌊t/3⌋, in wire c if t mod 3 = 0, b if t mod 3 = 1, and a if
t mod 3 = 2. Their gate selectors are 0. The cells of these rows beyond the
input, N_κ ≤ t < 3m, hold a variable that a gate sets to 0 (below).

**Gates.** 𝒞 is compiled from triton-vm's `AIR_CIRCUIT`, a list of nodes in
static single-assignment form: columns of the four out-of-domain rows,
challenges, constants in 𝔽, and sums and products of earlier nodes. Each
node becomes an *affine form* λ·v + c, with λ, c ∈ 𝔽 and v a variable or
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
then the sum over the types, minus Q, and a gate q_L = λ, q_C = c on the
variable v of the result λ·v + c, which states that the AIR relation holds.
Then come the gates of the deferred relation, and last q_L = 1 on a
variable *zero*, which states that zero = 0. The test
`gates_and_wiring_hold_on_random_inputs_that_satisfy_nothing` prints the
size of the AIR part alone: ⌈1,036/3⌉ = 346 input rows, for the
[`NUM_CIRCUIT_INPUTS`](air_inputs::NUM_CIRCUIT_INPUTS) = 1,035 + 1 = 1,036
inputs of the AIR relation and the blinder, and 8,168 gates. The test
`deferred::tests::print_circuit_sizes` prints the sizes of 𝒞_κ for the two
keys of the harness of triton-autoresearch (`plonk` in
`harness/src/programs.rs`), with its n = 2¹⁶ and its m:

| Key | Cells of y(π) | N_κ | Gates | Rows m + gates |
| :--- | ---: | ---: | ---: | ---: |
| padded height 2²⁰, no term | 8,458 | 9,494 | 35,949 | 39,114 |
| padded height 2¹⁸, 2 groups, e = 3 | 8,037 | 9,073 | 34,508 | 37,673 |

Here N_κ = 1,036 + the cells of y(π), m = ⌈9,494/3⌉ = 3,165, so that
3m = 9,495 ≥ N_κ for both keys, and the rows are at most 39,114 of the
n = 65,536. The remaining rows have all selectors 0.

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
their columns are equal, and P is the 8 columns of copy 0 and q_in, 9
columns.
`PlonkChecks` then writes the values of copy 0 at ζ into the slots of copy 1
before any check reads them, so the checks read the values of P either way.
The 3K = 6 elements 7^{w+3j} lie in distinct cosets of H: 7
generates 𝔽^×, so 7^e ∈ H only if (p − 1)/n divides e, and 0 < |e − e′| < 6
for any two of them. So all 3Kn labels are distinct.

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
The blinders θ₀, θ₁ ∈ 𝔼 are the elements at offset
[`record::BLINDER`](air_inputs::record::BLINDER) of the two records, which
the prover supplies in memory.

0. The verifier reads the keys κ₀ and κ₁ of the two records and takes the
   root of P for the pair from its table; it fails (error 721) if the table
   has no entry for the pair.
1. The sponge absorbs the 10 binding words of record 0, those of record 1,
   and the words of θ₀ and θ₁ followed by four zeros.
2. The prover commits to the tuple W := (a₀, b₀, c₀, a₁, b₁, c₁) of the
   wire polynomials, each of degree less than n + 172, by a Merkle root. The
   verifier reads the root from the secret input, absorbs it followed by five
   zeros, and squeezes β, γ, r ∈ 𝔼, words 0–2, 3–5 and 6–8.
3. The prover commits to the tuple Z := (z, s, t_G, t_{z,0}, t_{z,1}, t_{s,0},
   t_{s,1}, t_{s,2}). The verifier reads and absorbs its root in the same way
   and squeezes ζ ∈ 𝔼, words 0–2.
   - z is the *permutation accumulator*: z(1) = 1 and, for every x ∈ H,
     z(ωx)·∏_{j,w} (w_j(x) + β·7^{3j}σ_{j,w}(x) + γ) = z(x)·∏_{j,w} (w_j(x) + β·7^{w+3j}·x + γ).
   - s is the *input accumulator*: s(1) = 0 and, for every x ∈ H other than
     ω^{n−1},
     s(ωx) = s(x) + q_in(x)·((r³ − 1)·s(x) + Σ_j τʲ·(r²a_j(x) + r·b_j(x) + c_j(x))),
     with τ := r^{3m}.
   - The *constraint polynomials* are C_G := Σ_j rʲ·G_j with
     G_j := q_{j,M} a_j b_j + q_{j,L} a_j + q_{j,R} b_j + q_{j,O} c_j + q_{j,C};
     C_{z,0} := L₀·(z − 1); C_{z,1} the difference of the two sides of the
     step of z; C_{s,0} := L₀·s; C_{s,1} := (X − ω^{n−1}) times the
     difference of the two sides of the step of s; C_{s,2} := L_{n−1}·(s − v),
     with v defined in step 4. Each t_C is C/Z_H.
4. The prover sends the values of W, Z and P at ζ and of Z at ζω, in memory.
   The verifier computes

     v := Σ_j τʲ · Σ_{t < N_{κ_j}} x_{j,t}·rᵗ,

   where x_{j,t} is input t of copy j as the record of inner proof j gives
   it, by Horner's rule over the inputs of each copy, from the last cell of
   its last region to its first input. The regions are those that the
   descriptors of the record list, in their order; section
   [The Deferred Checks](#the-deferred-checks) says why they are those of
   `Shape::new(κ_j)`. It reads only the filled cells of a
   region, and multiplies by r to the number of the others in their place,
   so that the cells beyond the filled ones count as 0 whatever memory holds
   there. It
   checks C(ζ) = t_C(ζ)·Z_H(ζ) for the six constraint polynomials, with the
   values of step 4 in place of the polynomials (error 720).
5. The verifier writes three obligations with `write_pcs`: W at ζ, Z at ζ
   and ζω, and P at ζ, with the values of step 4, the root of P of step 0,
   and the degree bound d_y − 2 plus the number
   of points: d_y − 1 for W and P, and d_y for Z. The quotient Ξ_j of each
   obligation j then has degree bound B_j := d_j − 𝗆_j = d_y − 2, for its
   degree bound d_j and its number 𝗆_j of points. If the obligations are
   direct, the obligation verifier corrects each Ξ_j to degree bound d_y
   with DegCor(d_y, ψ₀, Ξ_j, d_y − 2) of the chapter Obligation Soundness
   (STIR paper, Definition 4.12), which is Ξ_j(x)·(1 + ψ₀x + (ψ₀x)²) for the
   challenge ψ₀ of that chapter. The factor is the same for the three
   obligations, so the key of a proof of V₂ has a term with e = 3. The domain of the
   obligations is D for a proof of V₂ of padded height 2¹⁸, a parameter of
   `PlonkChecks`. For a proof of V₂ of that padded height, the obligations
   are direct; for one of a larger padded height, they are not, and get
   obligation rounds. For one of a smaller padded height, the verifier of
   Triton VM rejects them (`UnsupportedObligation`; section
   [Soundness](#soundness), *Other padded heights*), so the prover of V₂
   pads to at least 2¹⁸ (open item 7).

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

- *Proven regime.* Let L := |List(u, B)|. For each member f of the list,
  fix a set S_f of exactly A points of D on which f agrees with u in all
  columns, and let c_x := |{f : x ∈ S_f}| for x ∈ D. Then Σ_x c_x = L·A.
  Also Σ_x c_x(c_x − 1) = Σ_{f ≠ f′} |S_f ∩ S_f′| ≤ L(L − 1)(B − 1), over
  ordered pairs, since two distinct tuples of polynomials of degree less
  than B differ in some column, whose difference has at most B − 1 roots.
  The Cauchy–Schwarz inequality gives Σ_x c_x² ≥ (Σ_x c_x)²/|D| =
  (L·A)²/|D|. So (L·A)²/|D| − L·A ≤ L(L − 1)(B − 1), and, divided by L/|D|,
  L·(A² − |D|(B − 1)) ≤ |D|·(A − B + 1). So, if A² > |D|(B − 1),

    L ≤ |D|(A − B + 1)/(A² − |D|(B − 1)).

  This is the bound of the chapter Soundness, eq. (67) of
  Dao–Kominers–Thaler, |D|(A − B)/(A² − |D|B), with B − 1 in place of B,
  which is at most that bound if A² > |D|B and A < |D|: the function
  B′ ↦ |D|(A − B′)/(A² − |D|B′) grows on B′ < A²/|D|, as its derivative has
  the sign of A(|D| − A). The count uses only the agreement of two tuples,
  so it holds for tuples as well as for single polynomials.
- *Conjectured regime.* The conjecture of the chapter Soundness gives the
  list size 2^{c₂·H₂(B/|D|)/η_B} for the code RS[D, B] at the radius
  1 − B/|D| − η_B. At radius δ = 1 − ρ − η, η_B = η − (B − d_y)/|D|. This
  page assumes the same bound for tuples, as the chapter Obligation Soundness
  does for the codes of its obligations.

**Lemma 2 (fixed tuple).** If the obligation of P holds at a radius δ′ with
(1 − δ′)·|D| > d_y − 2, then its only witness is P, the fixed tuple of the
pair of keys of the two records.

*Proof.* The root of P is the entry of the table of `PlonkChecks` for the pair
of keys, a constant of `PlonkChecks`: the root of the Merkle tree whose leaf
r is the hash of the row of the codewords of P at the r-th point of D. By
the definition of the chapter Obligation Soundness (section *Obligations*),
the functions of the obligation are the words whose rows hash to the
leaves; these are the codewords of P, and any other such words give a
collision of Tip5. For the compiled proof, the chapter's extractor for
roots that the prover chooses does not apply: a prover need not hash the
rows of P, since the root and the authentication paths of P are constants
that it can copy. The chapter has a second rule for this case. The statement of this page is
about the fixed program V₂, which a consumer of its claim knows. Each entry
of the table of roots of `PlonkChecks` is computable from that program: the
program fixes, with the entry, its key pair, n, m and the parameters of
Triton VM's STARK, from which P, its codewords on D and the tree whose root
is the entry are computed, as the harness does. So the chapter's rule for roots that are constants of the
program applies (section *Obligations* of the chapter): its extractor sets
the committed words of the obligation of P to the codewords of P of the
entry that the run selects. An opening that verifies against the root with
another row gives a collision of Tip5 on its path. A witness P̃ of
degree less than d_y − 1 agrees with them, and so with P, on at least
(1 − δ′)·|D| > d_y − 2 points of D, in all columns. P has degree less than
n < d_y − 1 too, so each column of P̃ − P has degree at most d_y − 2 and more
roots than that. So P̃ = P. ∎

For direct obligations, δ′ = δ, and (1 − δ)·|D| > d_y = ρ|D| > d_y − 2 in
both regimes. In the proven regime, 1 − δ ≥ √ρ₋ + η with ρ₋ = ρ − 1/|D|, and
√ρ₋ > 1/4 = ρ, as |D| > 16. In the conjectured regime, 1 − δ = ρ + η with
η > 0.

Let x̂_j and ŷ_j be the inputs that record j holds: the elements of the
AIR relation, read through its pointers and its tail, and the cells of its
regions, unfilled cells taken as 0. Paragraph *The regions of the record*
and the proof of soundness of section [Agreement](#agreement) show that
x̂_j = x(π_j) and ŷ_j = y(π_j) when the run of `StarkVerify` on π_j halts.

**Theorem.** Consider the protocol of section [The Protocol](#the-protocol)
with uniform challenges β, γ, r and ζ, each independent of the messages
before it, and records fixed before β, γ, r. For every prover, the
probability of the event that the verifier accepts, the three obligations
hold at radius δ, the
prover finds no collision of Tip5, and, for some j, x̂_j fails the AIR
relation or ŷ_j the deferred relation, is at most ε₁ + ε₂, where

  ε₁ = ℓ_W·(6Kn + (K − 1) + (3mK − 1))/|𝔼|,  ε₂ = ℓ_W·ℓ_Z·(7d_y − 13)/|𝔼|.

ε₁ bounds the part over β, γ, r and ε₂ the part over ζ.

*Proof.* The roots are absorbed before the challenges that follow them, so
List(u_W, d_y − 1) is fixed before β, γ, r, and List(u_Z, d_y) before ζ.
In V₂, the binding words and the blinders are absorbed first, and the
paragraph *Round-by-round* below bounds the probability that the records
are not fixed before β, γ, r. The binding
words are 10 words that the sponge of `StirVerify` squeezes after absorbing every
item of the inner transcript that the record depends on, the hints of STIR
and the roots against which the other words of the record are authenticated
included. The record holds the inputs x̂_j and ŷ_j, the key, which decides the circuit and
the root of P, and the descriptors of the regions, which decide which cells
enter v and in which order; these are the regions of `Shape::new` of the
key, the layout of the inputs of 𝒞_κ (paragraph *The regions of the record*
of section [Agreement](#agreement)). Its other words are words of the proof that
these roots fix, unless the prover finds a collision of Tip5 (section
[The Deferred Checks](#the-deferred-checks)). So the record, and with it
the inputs x_{j,t}, the circuits and P, are fixed before β, γ, r, unless two
inner transcripts with distinct records give the same 10 words, or the
prover finds a collision of Tip5. The cells beyond
the filled ones of each region count as 0 in v whatever memory holds there,
by the powers of r of step 4: a cell that memory held but no transcript
fixed could be chosen after r. The values of step 4 are
those of a witness W̃ ∈ List(u_W, d_y − 1) at ζ, of a witness
Z̃ = (z̃, s̃, …) ∈ List(u_Z, d_y) at ζ and ζω, and, by Lemma 2, of P.
Parts 2 to 4 hold for each W̃ ∈ List(u_W, d_y − 1) and any z̃, s̃, and Part 1
for each pair (W̃, Z̃); the union over the lists gives the factors ℓ_W and
ℓ_W·ℓ_Z.

*Part 1: the identities hold as polynomials.* Let F_C := C − t_C·Z_H, with
W̃, Z̃ and P in place of W, Z and P. Step 4 of section [The Protocol](#the-protocol) checks
F_C(ζ) = 0. Each F_C has degree at most 7d_y − 13: in C_{z,1}, z̃(ωX) has
degree at most d_y − 1 and each of the 6 factors at most d_y − 2, as σ_{j,w}
has degree less than n < d_y − 2; every other term has a lower degree. If some F_C is not
the zero polynomial, then, by the Schwartz–Zippel lemma, F_C(ζ) = 0 with
probability at most (7d_y − 13)/|𝔼| over ζ. Otherwise every C vanishes on H,
since Z_H does.

*Part 2: the gates.* C_G vanishes on H, so G₀(x) + r·G₁(x) = 0 for every
x ∈ H. If G_j(x) ≠ 0 for some j and x, then this is a nonzero polynomial of
degree at most K − 1 in r, which vanishes with probability at most
(K − 1)/|𝔼|. Otherwise the gate equation of copy j holds in every row of
copy j, for both copies.

*Part 3: the wiring.* Write f_q for the value of W̃ at position q of the 3Kn
positions, id_q for its label and σ̄ for the permutation of the 3Kn
positions that acts as σ_j on the positions of copy j, so that the label in
the permutation column at q is id_{σ̄(q)}. Let
Num(x) := ∏_{j,w} (w_j(x) + β·7^{w+3j}·x + γ), the product of the factors
f_q + β·id_q + γ of the positions q of row x, and
Den(x) := ∏_{j,w} (w_j(x) + β·7^{3j}σ_{j,w}(x) + γ), that of the factors
f_q + β·id_{σ̄(q)} + γ. C_{z,0} and C_{z,1} vanish on H, so z̃(1) = 1 and
z̃(ωx)·Den(x) = z̃(x)·Num(x) for every x ∈ H. If some factor of some Num(x)
is 0, which for fixed β happens for at most 3Kn values of γ, the argument
stops; this has probability at most 3Kn/|𝔼|. Otherwise, if z̃(x) ≠ 0, the
right side is not 0, so z̃(ωx) ≠ 0 and Den(x) ≠ 0; by induction from
z̃(1) = 1, z̃ and Den are not 0 on H. The product of the n equations then
gives ∏_q (f_q + β·id_q + γ) = ∏_q (f_q + β·id_{σ̄(q)} + γ), since ωⁿ = 1.
Consider both sides as polynomials Φ_id, Φ_σ in β and γ over 𝔼. If
Φ_id = Φ_σ, then,
since 𝔼[β, γ] has unique factorization and each factor is monic in γ, the
multisets {(id_q, f_q)} and {(id_{σ̄(q)}, f_q)} are equal; as the labels are
distinct, the pair with label id_q is (id_q, f_q) on the left and
(id_q, f_{σ̄⁻¹(q)}) on the right, so f is constant on the cycles of σ̄. If
Φ_id ≠ Φ_σ, then Φ_id − Φ_σ is a nonzero polynomial of total degree at most 3Kn, which
vanishes at (β, γ) with probability at most 3Kn/|𝔼|. So, except with
probability 6Kn/|𝔼|, each copy holds the same value at all positions of
each cycle.

*Part 4: the inputs.* C_{s,0}, C_{s,1} and C_{s,2} vanish on H, so
s̃(1) = 0, s̃ follows the step of s at ωⁱ for i < n − 1, and s̃(ω^{n−1}) = v,
since L₀ and L_{n−1} are 1 at 1 and at ω^{n−1}. q_in is 1 on rows 0 to m − 1
and 0 on rows m to n − 2, so, with f_{j,t} the value of copy j at the cell of
input t,

  s̃(ωᵐ) = Σ_{i<m} r^{3(m−1−i)}·Σ_j τʲ·(r²f_{j,3(m−1−i)+2} + r·f_{j,3(m−1−i)+1} + f_{j,3(m−1−i)}) = Σ_j τʲ·Σ_{t<3m} f_{j,t}·rᵗ,

and s̃(ω^{n−1}) = s̃(ωᵐ). By Parts 2 and 3 and Lemma 1, f_{j,t} = 0 for
N_{κ_j} ≤ t < 3m; set x_{j,t} := 0 there. So

  0 = s̃(ω^{n−1}) − v = Σ_j Σ_{t<3m} (f_{j,t} − x_{j,t})·r^{3mj + t}.

The exponents 3mj + t are distinct for j < K and t < 3m, so, if
f_{j,t} ≠ x_{j,t} for some j and t, the right side is a nonzero polynomial in
r of degree less than 3mK, which vanishes with probability at most
(3mK − 1)/|𝔼|. Otherwise each copy holds its inputs at the input positions.

By Lemma 1, applied to each copy with Parts 2 to 4, x̂_j satisfies the AIR
relation and ŷ_j the deferred relation, for both j. So the event of the
theorem needs, for some member of the lists, one of the events whose
probabilities Parts 1 to 4 bound. The terms of Parts 2 to 4 sum to the
numerator of ε₁, and the union over the lists gives ε₁ + ε₂. ∎

**Round-by-round.** Call a partial transcript of the protocol *doomed* if,
for some j, x̂_j fails the AIR relation or ŷ_j fails the deferred
relation, and, after β, γ, r, no W̃ ∈ List(u_W, d_y − 1)
makes C_G, C_{z,0}, C_{z,1}, C_{s,0}, C_{s,1} and C_{s,2} vanish on H for any
z̃, s̃, and, after ζ, no pair (W̃, Z̃) of the two lists has F_C(ζ) = 0 for all
six C. Parts 2 to 4 bound the probability that β, γ, r lift the doom by ε₁.
Part 1 bounds that of ζ by ε₂: a pair whose six F_C are the zero polynomial
makes the six C vanish on H, which the doom after β, γ, r excludes. A
transcript that is doomed after ζ is rejected, or one of its obligations does
not hold at radius δ. So ε₁ and ε₂ are round-by-round errors, and, by section
*From IOP to Non-Interactive Proof* of the chapter Soundness, for a prover
whose evaluations of Tip5, with those of the trees of P, number 𝒬, and
records fixed before β, γ, r, the
event of the theorem, with V₂ halting, has probability at most
𝒬·max(ε₁, ε₂) + 3(𝒬² + 1)/|𝔽|⁵. In V₂, the records are fixed before β,
γ, r unless two inner transcripts whose records differ, blinders aside, give
the same 10 binding words. With Tip5 modeled as a random oracle, as in that
section, this happens with probability at most 𝒬²/|𝔽|¹⁰. The term
3(𝒬² + 1)/|𝔽|⁵ does not count it: it bounds events of the transcript of the
PLONK proof, which starts after the binding words. So

  Pr[V₂ halts, its obligations hold at radius δ, the prover finds no
  collision of Tip5, and some x̂_j or ŷ_j fails its relation]
    ≤ 𝒬·max(ε₁, ε₂) + 𝒬²/|𝔽|¹⁰ + 3(𝒬² + 1)/|𝔽|⁵.

*How the cited theorem applies.* The theorem of section *From IOP to
Non-Interactive Proof* (Block et al., Theorem 3.15; Chiesa–Yogev, Theorems
26.1.1 and 31.3.1, with a straight-line extractor) bounds by
𝒬·ε_rbr + 3(𝒬² + 1)/|𝔽|⁵ the probability that the compiled prover ends with
a transcript whose state is not doomed after starting doomed, for a doom
function of the transcript and of the oracle words, the words that the
extractor reads from the prover's queries to Tip5. Here the oracle words are
u_W and u_Z of the roots of W and Z, which the chapter Obligation Soundness
treats in the same way: a root of an obligation counts as a message of the
prover, and its words are those that the extractor reads (section
*Obligations* of that chapter). They are fixed when the root is absorbed:
a leaf that the prover hashes after it has output the root inverts Tip5,
which the second term counts. The doom of this page after ζ ends in two
cases: `PlonkChecks` rejects, or some obligation does not hold at radius δ
on the extracted words. The second case is the doomed start of the proof of
V₂ in that chapter (section *The State Function*: "a false claim
starts doomed: either the component of the claim without obligations is
doomed, or some obligation does not hold, and its component is doomed"),
whose knowledge error that chapter bounds, with the same extractor. So the
event of the theorem of this page, in which every obligation holds on the
extracted words, needs a challenge β, γ, r or ζ that lifts the doom, and
the round-by-round bound applies to it. The words of P are those of Lemma 2.

**Other padded heights.** For a proof of V₂ of padded height 2ᵏ with
k < 18, the domain of its low-degree test is smaller than D, so the
obligations are not direct, and the verifier of Triton VM requires
B_j ≤ d_y′ for each (chapter Obligation Soundness, section *The Obligation
Rounds*), where d_y′ ≤ 2¹⁸ is the degree bound of that proof (the
randomized trace length of `Stark::randomized_trace_len`, at most 2¹⁸ for
k < 18) and
B_j = d_j − 𝗆_j = d_y − 2 = 2¹⁹ − 2 the quotient degree bound of obligation j
(step 5 of section [The Protocol](#the-protocol)). It rejects them. For a padded height above 2¹⁸, the obligations
are not direct, and
the proof of V₂ decides them at the radii δ_j of the obligation rounds. The
obligations stay on D, with the degree bounds of step 5, which `PlonkChecks`
fixes. Lemma 2 holds there: the chapter Obligation Soundness requires
δ_j < 1 − ρ_j − 1/|L_j|, with ρ_j := B_j/|L_j| for the domain L_j of
obligation j, here L_j = D. That is (1 − δ_j)|D| > B_j + 1, and
B_j = d_j − 𝗆_j = d_y − 2 for all three obligations (step 5 of section
[The Protocol](#the-protocol)). So (1 − δ_j)|D| > d_y − 1 > d_y − 2, the
condition of Lemma 2. The theorem holds with δ_j in place of δ, and with the list
sizes at δ_j, which this page does not compute. A consumer of the claim of V₂
that needs the numbers below accepts only proofs of V₂ of padded height 2¹⁸.

**Numbers.** At the workload, |D| = 2²¹ and d_y = 2¹⁹, the length of
`stark.ldt(PLONK_PADDED_HEIGHT).initial_domain()` and
`stark.ldt_degree_bound` for the padded height 2¹⁸ of the harness; K = 2,
n = 2¹⁶ (`log2_n` of the harness), and
3m = 9,495, for the largest input of the keys of the harness, N_κ = 9,494 at
padded height 2²⁰ without a term; the other key, padded height 2¹⁸ with 2
groups of exponent 3, has N_κ = 9,073 (`print_circuit_sizes`). Then
6Kn + (K − 1) + (3mK − 1) = 786,432 + 1 + 18,989 = 805,422 ≈ 2^19.62, and
7d_y − 13 = 3,670,003 ≈ 2^21.81. The obligations need STIR
(chapter Obligation Soundness). The optimization of the chapter STIR
Soundness, `StirParams::optimal` in triton-vm's `soundness_doc.rs`, chooses
η = 2⁻²⁰ in the proven regime and η = 2^−4.10 in the conjectured one at
padded height 2¹⁸. That function is private to the test
`soundness_chapter_agrees_with_code` of that file, which runs it only at
the padded heights `LOG2_TRACE_LENGTHS` = [28, 21] of the chapter. The
values here come from a one-off run of that test with two changes: its STIR
loop, `for log2_trace_len in LOG2_TRACE_LENGTHS` before
`computed_stir.entry(key)`, iterates over `[28_u32, 21, 19, 18]`, and the
test prints `computed_stir` instead of comparing the tables. The loop
builds, for each padded height,
`StirParams::new(k, |D|, |D|/4, rounds, t_M, log₂ p)` from
`stark.stir(1 << log2_trace_len).soundness_parameters()` and `Params` as the
test does, and calls `stir_params.optimal(&params, regime, false)` for
`Regime::Proven` and `Regime::Conjectured`. At 2²⁸ and 2²¹, its
`log2_eta` and `eps_rbr` are those of the chapter's results table: −19.10,
−3.80, −84.00, −136.58 and −21.00, −4.00, −84.00, −140.90. At 2¹⁸ it prints
`log2_eta` = −20.0 and −4.1, `log2_list_size` = 19.00 and 19.06, and
`eps_rbr` = −84.00 and −142.54, proven and conjectured.

In the proven regime, the list sizes follow from the bound of section
[Lists](#soundness). With η = 2⁻²⁰ and ρ₋ = (d_y − 1)/|D|, as `bounds` of
that file computes the radius,
A = ⌈(√ρ₋ + η)·|D|⌉ = ⌈2²¹·√(1/4 − 2⁻²¹) + 2⌉ = 2²⁰ + 1 = |D|/2 + 1, so
A² = |D|²/4 + |D| + 1 and A² − |D|(B − 1) = |D|·(d_y − B + 2) + 1. Then:

| B | A² − \|D\|(B − 1) | \|D\|(A − B + 1) | log₂ of the bound |
| :--- | ---: | ---: | ---: |
| d_y − 1 | 3\|D\| + 1 | \|D\|(2¹⁹ + 3) | 17.42 |
| d_y | 2\|D\| + 1 | \|D\|(2¹⁹ + 2) | 18.00 |
| d_y + 1 | \|D\| + 1 | \|D\|(2¹⁹ + 1) | 19.00 |
| d_y + 2 | 1 | \|D\|·2¹⁹ | 40.00 |

So ℓ_W ≤ 2^17.42 for B = d_y − 1 and ℓ_Z ≤ 2^18.00 for B = d_y. Each unit
of degree bound subtracts |D| from A² − |D|(B − 1): the bound is 2^19.00
at d_y + 1, 2⁴⁰ at d_y + 2, and there is none from d_y + 3 on. The
degree bounds of the obligations, d_y − 1 for W and P and d_y for Z
(step 5 of section [The Protocol](#the-protocol)), are those of the
polynomials they bound; d_y + 1 would cost one bit of ε₂, and d_y + 2 would
leave no useful bound. In the
conjectured regime, the list sizes are at most those of the conjecture at
η_B, 2^19.06 for both, as `log2_list_size` above. log₂ |𝔼| = 3·log₂ p = 192.00.
The table adds the unrounded logarithms:

| Regime | log₂ ℓ_W | log₂ ℓ_Z | log₂ ε₁ | log₂ ε₂ |
| :--- | ---: | ---: | ---: | ---: |
| Proven | 17.42 | 18.00 | 17.42 + 19.62 − 192.00 = −154.97 | 17.42 + 18.00 + 21.81 − 192.00 = −134.78 |
| Conjectured | 19.06 | 19.06 | 19.06 + 19.62 − 192.00 = −153.32 | 19.06 + 19.06 + 21.81 − 192.00 = −132.07 |

The run above gives the round-by-round error of the proof of V₂ without
obligations at padded height 2¹⁸: `eps_rbr` = 2^−84.00 in the proven regime
and 2^−142.54 in the conjectured one. The conjectured value is `eps_shift`
= −142.53990, the largest over the full rounds i of the error
ε_shift,i := (1 − δ_{i−1})^{t_{i−1}} + err*(d_i, ρ_i, δ_i,
t_{i−1} + s_i + 1) + err*(d_i/𝗄, ρ_i, δ_i, 𝗄) of the chapter STIR Soundness. The rows
`eps_shift_queries`, `eps_degree_correction` and `eps_shift_fold` are the
maxima over the full rounds of the three terms, each in its own round, so
their sum is an upper bound on `eps_shift`: 2^−142.59 (that is,
(1 − δ₀)^{t₀} = (1/4 + 2^−4.10)^{84}) + 2^−147.37 + 2^−153.99 = 2^−142.54.
Here it equals `eps_shift`, so the three maxima fall in the same round.

The obligations of V₂ add the error ε_D of the direct batch (chapter
Obligation Soundness, section *Direct Batch*):

  ε_D = 1/|𝔼| + (n_D − 1 + Σ_j (d_y − d_j + 𝗆_j))·ε_fw
        + Σ_j err*(d_j − 𝗆_j, ρ′_j, δ, c_j),

with n_D = 3 direct obligations, d_y − d_j + 𝗆_j = d_y − B_j = 2 for each
(step 5 of section [The Protocol](#the-protocol)), and widths c_j = 6, 8
and 17 (9 if the keys are equal). err*(d_j − 𝗆_j, ρ′_j, δ, c_j) is
(c_j − 1)·ε′_fw, with ε′_fw the false witness probability of
RS[D, d_y − 2] at radius δ, with η adjusted to that code. So
ε_D = 1/|𝔼| + 8·ε_fw + (5 + 7 + 16)·ε′_fw = 1/|𝔼| + 8·ε_fw + 28·ε′_fw
(20·ε′_fw for width 9).

- *Proven regime* (section *Proven Regime* of the chapter Soundness,
  ε_fw = (8/3)·|D|·θ³/(ρ₋·(|𝔼| − 1)) with
  θ = max(⌈√ρ₋/(2η)⌉, 3) + 1/2). For RS[D, d_y]: η = 2⁻²⁰, ρ₋ = (d_y − 1)/|D|,
  θ = 2¹⁸ + 1/2, log₂ ε_fw = log₂(8/3) + 21 + 3·18.00 + 2.00 − 192.00 =
  −113.58. For RS[D, d_y − 2] at the same radius:
  ρ′₋ = (d_y − 3)/|D|, η′ = (1 − δ) − √ρ′₋ = 2⁻¹⁹ with
  1 − δ = (2²⁰ + 1)/|D|, θ′ = 2¹⁷ + 1/2, and log₂ ε′_fw = −116.58. So
  log₂ ε_D = log₂(8·2^−113.58 + 28·2^−116.58) = −110.06 (−110.19 for
  width 9).
- *Conjectured regime* (ε_fw = ℓ·|D|/(|𝔼| − 1)). For RS[D, d_y],
  ℓ = 2^19.06 (`log2_list_size` of the run above), so
  log₂ ε_fw = 19.06 + 21 − 192.00 = −151.94. For RS[D, d_y − 2], the rate
  is smaller and η′ = η + 2/|D| larger, so ε′_fw ≤ ε_fw, and
  ε_D ≤ 36·ε_fw: log₂ ε_D ≤ log₂ 36 − 151.94 = 5.17 − 151.94 = −146.77
  (−147.13 for width 9, 28·ε_fw). 1/|𝔼| = 2⁻¹⁹² does not change the
  rounded values.

In this paragraph the symbols are those of the chapters, not of this page.
The challenges θ₀, ψ₀, τ₀ of the direct batch (chapter Obligation
Soundness) follow the batching weights μ, ν, γ of the chapter Soundness with
no prover message between them, and the chapter's ξ follows them, so the
chapter Obligation Soundness counts their errors in one verifier message:
ε_μνγ + ε_D + ε_ξ, with ε_μνγ = `eps_deep_weights` of the run above and
ε_ξ = ε_fw for the one word h₀ (the chapter's number of words is 1, as there
are no obligation rounds at padded height 2¹⁸). With the logarithms to
three decimals, this is 2^−104.642 + 2^−110.061 + 2^−113.585 = 2^−104.61 in the
proven regime and at most 2^−142.998 + 2^−146.770 + 2^−151.940 = 2^−142.89
in the conjectured one. Both are below
`eps_rbr`, so the round-by-round error of the proof of V₂ with its
obligations stays 2^−84.00 and 2^−142.54. In the proven regime, ε_D =
2^−110.06 is larger than ε₁ = 2^−154.97 and ε₂ = 2^−134.78; in the
conjectured regime, ε_D = 2^−146.77 is larger than ε₁ = 2^−153.32 and
smaller than ε₂ = 2^−132.07. In the proven regime, ε₁ and
ε₂ are below 2^−84.00. In the conjectured regime, ε₂ is larger than
2^−142.54, so ε₂ determines the conjectured security of V₂ (open item 4).

## Completeness

Suppose R(c₀, π₀) and R(c₁, π₁) hold, the terms of the obligations of c₀
and c₁ are supported (else `StarkVerify` fails with error 711), and the
table of `PlonkChecks` has an entry for the pair of keys (else
`PlonkChecks` fails with error 721; the table of the harness has the pairs
of equal keys only, open item 6). Then the circuits hold for the honest
inputs. x(π_j) satisfies the AIR relation, which the Rust verifier checks
(C5). y(π_j) satisfies the deferred relation: by the completeness of the
agreement of module [`verifier`](super), the `StarkVerify` that does not
defer halts on (c_j, π_j), so the checks 689, 686 and 230 to 232 pass on the
values it computes, which are the cells of y(π_j), and every inverse that it
takes exists. The gates of these checks compute the same expressions (section
[Agreement](#agreement)), with the same inverses, on the slots that the
verifier fills. The other slots add 0 and need γ_S ≠ 0 and α_c ≠ 0, which
hold for every cell the verifier writes (section
[The Deferred Checks](#the-deferred-checks)), so they add no error.
`Circuit::wires` sets the variable of each gate to its value, and the
variable of each inverse gate to x⁻¹, or to 0 for a flagged x = 0, so the
honest wires satisfy every gate, the assertions included, and hold one value
on each cycle.

The honest prover computes z by dividing by the factors
w_j + β·7^{3j}σ_{j,w} + γ, and fails if one of them is 0: for fixed β, at
most 3Kn values of γ, so with probability at most 3Kn/|𝔼|. `PlonkChecks`
inverts ζ − 1 and ζ − ω^{n−1}, which fails with probability at most 2/|𝔼|.
The honest polynomials meet the degree bounds of the obligations: the wires,
z and s have degree at most n + 171 < d_y − 1, and each t_C at most
7(n + 171) − n = 6n + 1,197 = 394,413 < d_y, the degree of t_{z,1}, the
largest. The obligations are well formed, as the chapter Obligation
Soundness defines, unless ζ or ζω lies in D ⊂ 𝔽. As ζω ∈ 𝔽 exactly when
ζ ∈ 𝔽, this has probability p/p³ = 1/p², and then the proof of V₂ cannot be
made. So the completeness error of the protocol is at
most (3Kn + 2)/|𝔼| + 1/p² = 393,218/p³ + 1/p² < 2⁻¹²⁷, with
3Kn + 2 = 3·2·2¹⁶ + 2 = 393,218, 393,218/p³ < 2^−173.4 and
1/p² < 2^−127.99.

## Zero-Knowledge

The inputs of the circuits, x(π_j) and y(π_j), and so the wires, are
secret; the pair of keys κ₀, κ₁ is not. The obligation of P carries the root
of P, the entry of the table of `PlonkChecks` for the pair, so the claim of
V₂ reveals the pair: the padded heights of the two inner proofs and the
forms of the terms of their obligations. The proof of V₂ reveals,
about the committed polynomials, the values of its obligations, which are
part of its claim, and, for direct obligations, the rows of the committed
words at its t₀ first-round queries (t₀ = 84 for the default parameters).
This section assumes that the proof of V₂ reveals nothing else about them;
the chapter Zero-Knowledge of triton-vm does not treat obligations yet.

**Blinding.** The prover adds to each wire, and to z and s, a multiple
φ(X)·Z_H of Z_H, with φ uniform among the polynomials of degree less than
172 ([`NUM_BLINDING_COEFFICIENTS`](prover::NUM_BLINDING_COEFFICIENTS)). This
leaves the values on H unchanged. At any 172 or fewer points outside H, the
values of φ are uniform and independent, and Z_H is not 0 there, so the
values of the blinded polynomial are uniform and independent of its values
on H. The points revealed lie outside H: D = 7·⟨ω_D⟩ is a coset of a group
that contains H and does not contain 7, and ζ, ζω lie outside 𝔽 except with
probability 1/p², since ζω ∈ 𝔽 exactly when ζ ∈ 𝔽. The revealed values are
functions of the following values. A first-round query x opens the rows of
W and Z at x; the quotients there are functions of the wires at x and of z
and s at x and ωx. The obligations give W and Z at ζ and Z at ζω; the
quotients at ζω are functions of the wires at ζω and of z and s at ζω and
ζω². So a wire is revealed at most at the t₀ + 2 points x, ζ and ζω, and z
and s at most at the 2t₀ + 3 points x, ωx, ζ, ζω and ζω². Paragraph
*Authentication paths* counts up to t₀ further rows of Z as revealed, which
reveal the wires at up to 2t₀ + 2 points. The test
`blinding_covers_the_revealed_points_of_every_padded_height` checks
2t₀ + 3 < 172 for the parameters of every padded height, so each of z and s
keeps at least one coefficient of φ that the revealed values do not
determine, and so does each wire.

**Authentication paths.** The Merkle trees of W and Z are not salted, so the
authentication paths reveal the digests of rows that are not opened. As in
section *Zero-Knowledge IOP to Zero-Knowledge IP* of the chapter
Zero-Knowledge of triton-vm, a distinguisher learns a row from its digest
only if it hashes that row. Let R be the set of the at most 2t₀ + 3 points
x, ωx, ζ, ζω and ζω², over the first-round queries x, at which the revealed
values determine z and s (paragraph *Blinding*). For any point x′ ∉ R, the
blinding φ of z is uniform at the at most 2t₀ + 4 ≤ 172 points R ∪ {x′},
so z(x′) is uniform given the revealed values, and so is s(x′). Consider a
row of Z at a position x′ ∈ D that is not opened.

- If x′ ∉ R, the row holds z(x′), which is uniform given the revealed
  values.
- If x′ = ωx for a query x, and ωx′ ∉ R, the row holds t_{s,1}(x′), which
  is s(ωx′)·(x′ − ω^{n−1})/Z_H(x′) plus values at x′. The factor of
  s(ωx′) is not 0, as x′ ∈ D lies outside H, and s(ωx′) is uniform given
  the revealed values and the other words of the row, which depend on s
  only through s(x′) ∈ s(R). So t_{s,1}(x′) is uniform.
- Otherwise x′ = ωx and ωx′ ∈ R. ωx′ is not ζ, ζω or ζω², which lie
  outside 𝔽 ⊇ D except with probability 1/p², and not ωx″ for a query
  x″, as x″ = x′ is not opened. So ωx′ = x″ for a query x″, and the row
  is a function of z and s at x′ and ωx′, both in R, and of the wires at
  x′. This section counts such a row as revealed. The wires are then
  revealed at at most 2t₀ + 2 points, the queries x, these x′, ζ and ζω,
  which leaves z, s and R unchanged.

In the first two cases, each of the 𝒬_D evaluations of Tip5 that a
distinguisher makes (a count of its own, not the 𝒬 of the notation) matches the row with
probability at most 1/|𝔼|, so the rows of Z leak with probability at most
|D|·𝒬_D/|𝔼|. For W, a row at a point x′ where the wires are not revealed
holds a₀(x′), which is uniform given the revealed values, as the blinding
of a₀ is uniform at the at most 2t₀ + 3 < 172 points; so the bound for W is
the same.

**The quotients.** Each t_C at a revealed point y is C(y)/Z_H(y), a function
of the values of W, z and s at y and ωy, of P, of the challenges, and, for
t_{s,2}, of v. Without the blinders, the values s(ζ) and t_{s,2}(ζ) in the
claim would determine v, through C_{s,2}(ζ) = t_{s,2}(ζ)·Z_H(ζ), and v is a
function of the secret inputs. The blinder θ_j is input t_θ := 1,035 of
copy j ([`air_inputs::NUM_INPUTS`]), so, with τ = r^{3m} as in step 3 of
section [The Protocol](#the-protocol),
v = v′ + r^{t_θ}·θ₀ + r^{3m + t_θ}·θ₁ = v′ + r^{t_θ}·(θ₀ + τ·θ₁), where v′
does not depend on θ₀ and θ₁. The prover draws θ₀ and θ₁ uniformly;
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
in page 0, where, by assumption, neither run of `StarkVerify` writes
anything but its record (open item 3). R, ≃, ε_ND and the rows C5, C16, S7
and S8 are those of the agreement of module `verifier`. `PlonkChecks` also
reads memory outside the records, through record
0 after the run on (c₁, π₁): the out-of-domain rows of π₀ and the regions of
record 0. These lie in the encoding of π₀, in the proof hints of π₀ in page
0, and in pages that the run on (c₀, π₀) obtained from `DynMalloc`, which
hands out each page once. That the run on (c₁, π₁) writes to none of them is
assumed (open item 3).

1. **Completeness.** If R(c₀, π₀) and R(c₁, π₁) hold, the terms of the
   obligations of c₀ and c₁ are supported, and the table of `PlonkChecks`
   has an entry for the pair of keys (section [Completeness](#completeness)),
   then V₂ᴾ halts with
   the nondeterminism of both `StarkVerify` runs, followed by the
   nondeterminism of the PLONK proof that `prover::prove` computes from one
   [`CopyInput`](prover::CopyInput) per pair: the input of the AIR relation,
   `AirInputs::of(…).inputs()`, and the cells and the binding words of the
   record that the run of `StarkVerify` writes, as `plonk_proof` of the
   harness of triton-autoresearch assembles them after a first run. This
   nondeterminism is the two roots as secret input, the values and the
   blinders in memory, and the witnesses of the obligations. V₂ᴾ writes the
   obligations of these witnesses, which hold, except with the completeness
   error of section [Completeness](#completeness).
2. **Soundness.** For every prover whose evaluations of Tip5, with those of
   the trees of P, number 𝒬, and that
   chooses (c₀, π₀, c₁, π₁) and `NonDeterminism`, the probability of the
   event that V₂ᴾ halts, the three obligations it writes hold at radius δ,
   and, for some j, R(c_j, π′_j) fails for every π′_j ≃ π_j, is at most
   𝒬·max(ε₁, ε₂) + 𝒬²/|𝔽|¹⁰ + 3(𝒬² + 1)/|𝔽|⁵ (section
   [Soundness](#soundness)), plus the probability of a collision of Tip5,
   plus ε_ND for each run of `StarkVerify`.

*The regions of the record.* The words of the record other than the cells
and the blinder are written by the tasm code of `StarkVerify`, `StirVerify`
and `ObligationRounds`; none of them is read from `NonDeterminism`
unchecked. For a run that reaches the end of `StarkVerify`, they are those
of `Shape::new(κ)` for the key κ of the record:

- *The key.* `defer_key` writes 16·h for the log₂ padded height h, an item of
  the proof, and sets the number of regions to 0;
  `term_scalars_of_claim` adds 4g + e, for the g groups and the exponent of
  the term, if the claim has obligations, after asserting g ≤ 3 and a
  supported term (711). This is `key_code(κ)`, and `Key::from_code` inverts
  it.
- *The parameters.* The count, kind and cells of every region below are
  computed from the STIR parameters that `DeriveStirFromStark` writes for h,
  which equal those of `Stark::stir` (agreement of module `verifier`, test
  `parameters_in_memory_match_rust`, for every h from 8 to 28), and
  `Shape::new` takes its parameters from `Stark::stir` through `stir_for`.
  So `cells` is a constant of the key. The rounds are numbered as in the
  agreement of module `verifier`: full round i, for 1 ≤ i ≤ M, reads
  t_{i−1} in-domain queries and samples s_i out-of-domain points, and the
  final round M + 1 reads t_M in-domain queries. Call c, for 0 ≤ c ≤ M,
  processes the queries of round c + 1, so it has t_c in-domain queries,
  and `Shape::rounds` holds (t_{i−1}, s_i) at index i − 1. t₀ is `Stir::num_first_round_queries`, which equals `Shape::t0` for every
  h from 8 to 28 (`print_circuit_sizes`).
- *The scalars* (`defer_before_stir` in `stark_verify.rs`): one region of
  elements of 𝔼, of `scalar::FIXED` + 1 + 4M cells, all filled, as
  `Shape::num_scalars` gives with M + 1 calls.
- *Per call* (`defer_calls` in `stir.rs`), for the M + 1 calls in order,
  with t the in-domain queries of the call: a region of words of t·(3𝗄 + 2)
  cells for the leaves, one of words of 5t cells for the leaf records, and,
  after the first call, one of elements of 𝔼 of 𝗄t cells for the quotient
  values. Their filled cells are the count of leaves of the call times
  3𝗄 + 2, 5 and 𝗄. The count is the number of leaves of the `StirResponse`,
  which the checks 690 and 682 equal to the number of distinct folded
  indices among the t indices that the sponge samples (row S3 of the
  agreement of module `verifier`). So it is at most t, and fixed by the
  transcript.
- *Per full round i* (`defer_rounds`): two regions of elements of 𝔼 of
  t_{i−1} + s_i cells for A_S and M_S, whose filled cells are the number
  |G_i| of points of the quotient set G_i, the count of call i − 1 plus s_i
  (`precompute`), at most t_{i−1} + s_i; and one of elements of 𝔼 of 2s_i
  cells, all filled, for the out-of-domain points and answers:
  `collect_ood` takes s_i of them, the number that 681 checks.
- *The final round* (`finish_deferred`): two regions of elements of 𝔼 of
  `Stir::final_degree` + 1 cells, the final polynomial and H_S, whose filled
  cells are the length of the final polynomial, an item of the proof, which
  685 bounds by the number of cells.
- *The first-round queries* (`after_main_loop` in `stark_verify.rs`): three
  regions of 4t₀ words, 5t₀ elements of 𝔼 and 4t₀ words, all filled, with t₀
  the parameter that `num_queries_alloc` holds.
- *The term* (`term_regions` in `obligations.rs`): if the claim has
  obligations, one region of elements of 𝔼 of t₀ cells, all filled, per group,
  over the same g groups as the key; t₀ is the length of the list of revealed
  indices, which `sample_loop_out` fills with t₀ indices (row C18 of the
  agreement of module `verifier`).

These are the regions of `Shape::regions`, in its order: the scalars, the
calls, the full rounds, the final polynomial and H_S, the first-round
queries and the groups. A key has at most 53 regions and 52 scalars for
every h from 8 to 28 (`print_circuit_sizes`), within the
`MAX_REGIONS` = 64 descriptors and `MAX_SCALARS` = 64 scalars of the
record, so no descriptor overwrites another word of the record. In every
region, filled ≤ cells, so `PlonkChecks` multiplies by r^{cells − filled}
for the unfilled cells, which counts them as 0. The addresses are those of
the memory that holds the filled cells. [`read_cells`](deferred::read_cells)
asserts this agreement on honest proofs: in the tests
`deferred_checks_hold_in_the_circuit` of `stark_verify` and
`a_proof_for_the_deferred_checks_of_two_proofs_passes` of `checks`, and in
`plonk_proof` of the harness of triton-autoresearch, for its keys.

*Proof of completeness.* By the completeness of `StarkVerify`, each run
halts. Its record holds x̂_j = x(π_j), by the argument for C5 at the end of
the proof of soundness below, which holds for every run that halts; the test
of section [The Relation](#the-relation) checks it on two proofs.
`AirInputs::inputs` computes x(π_j) as the Rust verifier does. By paragraph
*The regions of the record*, the record holds ŷ_j = y(π_j) in the regions
of `Shape::new` of its key, the layout of the circuit. The prover absorbs the
binding words of the records, as `PlonkChecks` does, and uses their cells.
By section [Completeness](#completeness), the circuits hold for these
inputs, so the PLONK proof passes `PlonkChecks`, by section
[The Protocol](#the-protocol), except where section
[Completeness](#completeness) says.

*Proof of soundness.* Outside the event of probability 𝒬·max(ε₁, ε₂) +
𝒬²/|𝔽|¹⁰ + 3(𝒬² + 1)/|𝔽|⁵ of paragraph *Round-by-round* of section
[Soundness](#soundness), and without a collision of Tip5, if V₂ᴾ halts and
its obligations hold, then x̂_j satisfies the AIR relation and ŷ_j the
deferred relation, for both j. Fix j. By paragraph *The regions of the
record*, ŷ_j = y(π_j); the end of this proof shows x̂_j = x(π_j). `StarkVerify` with
`deferring_air` performs on (c_j, π_j) every check of `StarkVerify`, on the
same values, except four kinds: C5; per full round of STIR, the check 689;
the check 686 of the final round, S7; and, per first-round query, the
comparison of the DEEP value with the revealed value, C16 and S8 (errors 230
to 232). In their place it writes the record and the DEEP buffer, and its
leaf records have the layout of [`LEAF_RECORD`](deferred::LEAF_RECORD); no
other check reads these.

*The deferred relation gives 689, 686 and C16.* Compare `deferred::gates`
with the pieces of `StirVerify` and `StarkVerify`. The cells are the values
that these pieces read. On a leaf slot of call c that the verifier fills,
the flag is 1, so each flagged inverse is an inverse, as `invert` and
`x_invert` require. The gates of the slot compute:

- the fold F of the leaf: Σ_l v_l z_l/(α_c − z_l), with z_l = x·ν^l for
  the leaf values v_l and a root ν of unity of order 𝗄, in the first call,
  as `fold`; and Σ_l q_l(1 − χ_l)ν^l/((a − ν^l)(1 − υ·ν^l)) in the
  others, with the quotient values q_l, a = α_c/x, υ = ψ·x, and ψ and χ_l from the
  scalars of the previous round, as `fold_dc`;
- the answer μ·F with μ := (α_c^𝗄/y − 1)/𝗄, as `answer`;
- (A_S(γ_S) − μ·F)/(γ_S − y) for N, with the final polynomial in place of
  A_S in the final call, and the factor γ_S − y for Z, as `node_loop`;
- after the first call, Σ_l (v_l − Z·q_l)/(γ_S − x·ν^l) for W, as
  `w_steps`, and 1/(γ_S^𝗄 − y) for SW, as `sw_loop`.

The other slots add 0 and the factor 1 (section
[The Deferred Checks](#the-deferred-checks)). The out-of-domain pairs of a
full round add (A_S(γ_S) − answer)/(γ_S − point) to N and γ_S − point to Z,
as `ood_loop`. So N, Z, W and SW are the values of `StirVerify`. Call c
processes the queries of round c + 1, in the numbering of paragraph *The
regions of the record*. The assertion of call c, for 1 ≤ c ≤ M,
SW·𝗄γ_S^{𝗄−1}·A_S(γ_S) + N − W − M_S(γ_S) = 0 with SW and W of call c and
A_S, N and M_S of call c − 1, is the check 689 of `check_prev` for full
round c; that of the
final call, H_S(γ_S) − N = 0, is the check 686 of `check_final`. The
assertion of query q is the sum of the four DEEP quotients and of the term
of the obligations, minus the revealed value: the comparison of C16, with
the weights and points of the scalars. So these checks pass.

So every check of the agreement other than C5 holds for the run, rows S7
and C16 and the binding of the proof hints by 689 and 686 (section *Inputs
from `NonDeterminism`* there) included, and, by the
proof of agreement of module `verifier`, the Rust verifier performs every
check other than C5 on (c_j, π′_j) for some π′_j ≃ π_j and passes, except
with ε_ND or a collision of Tip5. For C5, the words of x(π_j) in record j are
computed by the pieces that row C5 and the rows of the transcript name for
the Rust verifier's values: the pointers to the out-of-domain rows, which the
proof iterator reads as the Rust verifier reads them; the challenges, which
`NewGenericDynClaim` computes as `Challenges::new` does; the quotient weight,
α on this page and κ in row 6 of the transcript of module `verifier`; the
inverses of the zerofiers, which `ZerofiersInverse`, the piece that
`DivideOutZerofiers` calls in C5, computes; and Q, which the calls of
`HornerEvaluation` of C5 compute. So record j holds x̂_j = x(π_j) =
x(π′_j), since the items that x depends on are not authentication
structures. The AIR relation holds for x̂_j, so C5 holds, and the Rust verifier accepts
(c_j, π′_j). ∎

## Open Items

1. The chapter Zero-Knowledge of triton-vm does not treat obligations; the
   zero-knowledge of the proof of V₂ assumes that it reveals the committed
   words of a direct obligation only at its first-round queries.
2. Obligations that are not direct reveal more points (section
   [Zero-Knowledge](#zero-knowledge)).
3. This page assumes that neither run of `StarkVerify` writes to page 0
   outside its record. It also assumes that the words that `PlonkChecks` reads through
   the pointers of record 0, the out-of-domain rows of π₀, are not written
   after the run on (c₀, π₀) absorbs them. In the harness, the encoding of
   the claims and proofs starts at address 0, the proof hints of π₀ and π₁
   lie at 2³⁰ and 2³¹ (`PROOF_HINTS_ADDRESSES`), record 0 at 3·2³⁰ and
   record 1 at 3·2³⁰ + 2¹⁶ (`AIR_RECORD_ADDRESSES`), and the values of the
   PLONK proof at 3·2³⁰ + 2·2¹⁶ (`PLONK_VALUES_ADDRESS`). An encoding of
   more than 2³⁰ words would reach the proof hints of π₀, and one of more
   than 3·2³⁰ words would reach record 0, which the run on (c₀, π₀) writes
   after it absorbs the out-of-domain rows. It assumes, last, that the run on
   (c₁, π₁) writes neither to the encoding of π₀, nor to the proof hints of
   π₀, nor to the pages that the run on (c₀, π₀) obtained from `DynMalloc`,
   where the regions of record 0 lie (section [Agreement](#agreement)).
4. In the conjectured regime, ε₂ is larger than the round-by-round error of
   the proof of V₂ (section [Soundness](#soundness)). Checking the identities
   at a second point ζ′ would square the factor (7d_y − 13)/|𝔼|, at the cost
   of the values and obligations at ζ′ and ζ′ω.
5. The chapter Obligation Soundness requires η > 2/|D|. At padded height
   2¹⁸, the proven regime has η = 2/|D|. The chapter uses the requirement
   for δ < 1 − √ρ, which holds for η > √ρ − √ρ₋, and √ρ − √ρ₋ < 2/|D|.
6. The harness sizes the domain of the obligations for a proof of V₂ of
   padded height 2¹⁸ (`PLONK_PADDED_HEIGHT`); the
   numbers of section [Soundness](#soundness) are those of 2¹⁸. The table
   of roots of the harness has the pairs of equal keys of the recursion chain only.
7. The verifier of Triton VM rejects a proof of V₂ of padded height below
   2¹⁸ (section [Soundness](#soundness), *Other padded heights*). The prover
   of V₂ must pad to at least 2¹⁸, which `Prover::set_min_padded_height`
   does. The harness does not call it: in row 5 of
   `measurements/avorai-k56.md` of triton-autoresearch, measured at
   triton-vm `08dd89bc` and tasm-lib `d08fb219`, the largest table of V₂,
   the Hash Table, has 249,965 rows, with 2¹⁷ < 249,965 ≤ 2¹⁸. Later
   commits change the proof version, and so the challenges and, slightly,
   the table heights: in the benchmarks of `StarkVerify`, commit
   "Update sign-off fingerprints and benchmarks for proof version 12", by at
   most 966 rows or 3.6 %. For a padded height of 2¹⁷, the Hash Table of
   V₂ would have to lose 249,965 − 131,072 = 118,893 rows, 47.6 % of its
   rows; no measurement shows the heights at the current commits.
