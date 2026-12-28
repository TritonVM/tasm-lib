//! The circuit of one AIR relation as PLONK gates, and the prover of the
//! PLONK proof that [`PlonkChecks`] checks.
//!
//! The circuit is compiled from [`AIR_CIRCUIT`]. A value of the circuit is an
//! affine form `κ·v + c` of at most one wire variable `v`, with `κ` and `c`
//! in the base field. A sum or product with a constant changes the form and
//! adds no gate. A sum of two forms with distinct variables, and a product of
//! two forms with variables, each add one gate
//! `q_M a b + q_L a + q_R b + q_O c + q_C = 0` whose output `c` is a new
//! variable. Rows `0..m` hold the input of the AIR relation followed by the
//! blinder, three elements per row; then come the gates, then rows with all
//! selectors zero. No gate reads the blinder.

use itertools::Itertools;
use num_traits::Zero;
use rand::prelude::*;
use triton_vm::air_circuit::AIR_CIRCUIT;
use triton_vm::air_circuit::Node;
use triton_vm::arithmetic_domain::ArithmeticDomain;
use triton_vm::challenges::Challenges;
use triton_vm::obligation::ObligationWitness;
use triton_vm::prelude::*;
use twenty_first::math::traits::ModPowU32;
use twenty_first::math::traits::ModPowU64;
use twenty_first::math::traits::PrimitiveRootOfUnity;
use twenty_first::prelude::Polynomial;
use twenty_first::prelude::Sponge;

use super::air_inputs::AirInputs;
use super::air_inputs::NUM_AUX;
use super::air_inputs::NUM_CIRCUIT_INPUTS;
use super::air_inputs::NUM_MAIN;
use super::checks::COPIES;
use super::checks::COSET_GENERATOR;
use super::checks::P_COPY_WIDTH;
use super::checks::P_WIDTH;
use super::checks::P_WIDTH_EQUAL;
use super::checks::PlonkChecks;
use super::checks::val;
use super::deferred::Shape;

/// The number of random coefficients of the multiple of `X^n - 1` that
/// blinds each wire and each accumulator. A proof that discharges the
/// obligations reveals each accumulator at most at the points `x` and `ωx` of
/// each first-round query `x` and at `ζ`, `ζω` and `ζω²`, so at `2·t₀ + 3`
/// points for `t₀` first-round queries, and the wires at fewer. One more
/// coefficient keeps the rows that the authentication paths hash but do not
/// open from being determined by the revealed values.
pub const NUM_BLINDING_COEFFICIENTS: usize = 172;

/// `κ·v + c`, or the constant `c` if `v` is `None`.
#[derive(Debug, Copy, Clone)]
pub(super) struct Affine {
    var: Option<usize>,
    coef: BFieldElement,
    cst: BFieldElement,
}

impl Affine {
    pub(super) fn constant(cst: BFieldElement) -> Self {
        let coef = bfe!(0);
        Self {
            var: None,
            coef,
            cst,
        }
    }

    pub(super) fn var(var: usize) -> Self {
        Self {
            var: Some(var),
            coef: bfe!(1),
            cst: bfe!(0),
        }
    }

    /// `s` times the form.
    pub(super) fn scale(self, s: BFieldElement) -> Self {
        if s.is_zero() {
            return Self::constant(bfe!(0));
        }
        Self {
            coef: self.coef * s,
            cst: self.cst * s,
            ..self
        }
    }

    /// The form plus the constant `c`.
    pub(super) fn plus(self, c: BFieldElement) -> Self {
        Self {
            cst: self.cst + c,
            ..self
        }
    }
}

/// How the witness assigns the wire that a gate determines.
#[derive(Debug, Copy, Clone)]
enum Assign {
    /// `c = q_M a b + q_L a + q_R b + q_C`, for `q_O = -1`.
    Output,

    /// `b = num/(κ·a + c)`, or 0 if `κ·a + c = 0`, with `num` the value of
    /// wire `c` times `-q_O`, plus `-q_C`.
    Inverse {
        coef: BFieldElement,
        cst: BFieldElement,
    },

    /// The gate determines no wire.
    Check,
}

/// One gate: `q_M a b + q_L a + q_R b + q_O c + q_C = 0` on the variables in
/// `a`, `b` and `c`; `None` is a wire that no constraint reads.
#[derive(Debug, Copy, Clone)]
struct Gate {
    q: [BFieldElement; 5],
    wires: [Option<usize>; 3],
    assign: Assign,
}

/// The circuit of one AIR relation, and of the deferred checks of a
/// [`Shape`] if it has one.
#[derive(Debug, Clone)]
pub struct Circuit {
    pub log2_n: u32,

    /// The number of input rows. Input cells beyond `num_inputs` hold
    /// `zero`.
    pub num_input_rows: usize,

    /// The number of inputs: [`NUM_CIRCUIT_INPUTS`], then the cells of the
    /// shape's regions.
    pub num_inputs: usize,

    /// The gates, in rows `num_input_rows..`.
    gates: Vec<Gate>,

    /// The number of variables: the inputs, then the gate outputs and
    /// `zero`.
    num_vars: usize,

    /// The variable of the input cells beyond the input, which the last gate
    /// sets to 0.
    zero: usize,
}

/// The index of the input of the circuit that `node` reads, if any.
fn input_index(node: Node) -> Option<usize> {
    let tail = 2 * NUM_MAIN + 2 * NUM_AUX;
    match node {
        Node::MainCurr(i) => Some(i),
        Node::AuxCurr(i) => Some(NUM_MAIN + i),
        Node::MainNext(i) => Some(NUM_MAIN + NUM_AUX + i),
        Node::AuxNext(i) => Some(2 * NUM_MAIN + NUM_AUX + i),
        Node::Challenge(i) => Some(tail + i),
        _ => None,
    }
}

/// The row and the wire (0, 1, 2 for `a`, `b`, `c`) of input `t` when the
/// input takes `m` rows.
fn input_cell(t: usize, m: usize) -> (usize, usize) {
    (m - 1 - t / 3, 2 - t % 3)
}

pub(super) struct Builder {
    gates: Vec<Gate>,
    num_vars: usize,
}

impl Builder {
    fn gate(&mut self, q: [BFieldElement; 4], a: Option<usize>, b: Option<usize>) -> Affine {
        let c = self.num_vars;
        self.num_vars += 1;
        let [q_m, q_l, q_r, q_c] = q;
        self.gates.push(Gate {
            q: [q_m, q_l, q_r, -bfe!(1), q_c],
            wires: [a, b, Some(c)],
            assign: Assign::Output,
        });
        Affine::var(c)
    }

    pub(super) fn add(&mut self, x: Affine, y: Affine) -> Affine {
        let cst = x.cst + y.cst;
        match (x.var, y.var) {
            (None, _) => Affine { cst, ..y },
            (_, None) => Affine { cst, ..x },
            (Some(u), Some(v)) if u == v => {
                let coef = x.coef + y.coef;
                if coef.is_zero() {
                    Affine::constant(cst)
                } else {
                    Affine { coef, cst, ..x }
                }
            }
            (a, b) => self.gate([bfe!(0), x.coef, y.coef, cst], a, b),
        }
    }

    pub(super) fn sub(&mut self, x: Affine, y: Affine) -> Affine {
        self.add(x, y.scale(-bfe!(1)))
    }

    pub(super) fn mul(&mut self, x: Affine, y: Affine) -> Affine {
        match (x.var, y.var) {
            (None, _) => y.scale(x.cst),
            (_, None) => x.scale(y.cst),
            (a, b) => self.gate(
                [
                    x.coef * y.coef,
                    x.coef * y.cst,
                    x.cst * y.coef,
                    x.cst * y.cst,
                ],
                a,
                b,
            ),
        }
    }

    pub(super) fn pow(&mut self, x: Affine, exponent: usize) -> Affine {
        let mut acc = Affine::constant(bfe!(1));
        for bit in (0..usize::BITS - exponent.leading_zeros()).rev() {
            acc = self.mul(acc, acc);
            if exponent >> bit & 1 == 1 {
                acc = self.mul(acc, x);
            }
        }
        acc
    }

    /// A variable `i` with `x·i = num`, `num` = 1 if `None`: the inverse of
    /// `x` times `num`. If `x` is 0, the gate holds only if `num` is 0; then a
    /// second gate, `i·(1 - num) = 0`, sets `i = 0`, for a flag `num` ∈ {0, 1}.
    /// Panics on a constant `x`.
    pub(super) fn inv(&mut self, x: Affine, num: Option<Affine>) -> Affine {
        let v = x.var.expect("the inverse of a constant");
        let i = self.num_vars;
        self.num_vars += 1;
        let flagged = num.is_some();
        let num = num.unwrap_or(Affine::constant(bfe!(1)));
        self.gates.push(Gate {
            q: [x.coef, bfe!(0), x.cst, -num.coef, -num.cst],
            wires: [Some(v), Some(i), num.var],
            assign: Assign::Inverse {
                coef: x.coef,
                cst: x.cst,
            },
        });
        if flagged {
            // i - (κ·f + c)·i = -κ·f·i + (1 - c)·i
            self.gates.push(Gate {
                q: [-num.coef, bfe!(0), bfe!(1) - num.cst, bfe!(0), bfe!(0)],
                wires: [num.var, Some(i), None],
                assign: Assign::Check,
            });
        }
        Affine::var(i)
    }

    /// `num/x`, with `x` checked to be nonzero.
    pub(super) fn div(&mut self, num: Affine, x: Affine) -> Affine {
        let i = self.inv(x, None);
        self.mul(num, i)
    }

    /// A gate that holds if `x` is 0. Panics on a constant `x`.
    pub(super) fn assert_zero(&mut self, x: Affine) {
        let v = x.var.expect("a constant check");
        self.gates.push(Gate {
            q: [bfe!(0), x.coef, bfe!(0), bfe!(0), x.cst],
            wires: [Some(v), None, None],
            assign: Assign::Check,
        });
    }

    /// Horner's rule at `x` over `coefficients`, the last one first.
    pub(super) fn horner(&mut self, coefficients: &[Affine], x: Affine) -> Affine {
        let mut acc = Affine::constant(bfe!(0));
        for &c in coefficients.iter().rev() {
            let shifted = self.mul(acc, x);
            acc = self.add(shifted, c);
        }
        acc
    }
}

impl Circuit {
    /// The circuit of [`AIR_CIRCUIT`] on `2^log2_n` rows. Panics if it does
    /// not fit.
    pub fn new(log2_n: u32) -> Self {
        Self::build(log2_n, NUM_CIRCUIT_INPUTS.div_ceil(3), None)
    }

    /// The circuit of [`AIR_CIRCUIT`] and of the deferred checks of
    /// `shape`, on `2^log2_n` rows with `num_input_rows` input rows. Panics
    /// if it does not fit.
    pub fn with_shape(log2_n: u32, num_input_rows: usize, shape: &Shape) -> Self {
        Self::build(log2_n, num_input_rows, Some(shape))
    }

    fn build(log2_n: u32, num_input_rows: usize, shape: Option<&Shape>) -> Self {
        let num_inputs = NUM_CIRCUIT_INPUTS + shape.map_or(0, Shape::num_cells);
        assert!(num_inputs <= 3 * num_input_rows, "the input does not fit");
        let mut b = Builder {
            gates: vec![],
            num_vars: num_inputs,
        };
        let mut values: Vec<Affine> = Vec::with_capacity(AIR_CIRCUIT.nodes.len());
        for &node in AIR_CIRCUIT.nodes {
            let value = match node {
                Node::BConst(c) => Affine::constant(c),
                Node::XConst(_) => panic!("the circuit has a constant outside the base field"),
                Node::Add(x, y) => b.add(values[x], values[y]),
                Node::Mul(x, y) => b.mul(values[x], values[y]),
                _ => Affine::var(input_index(node).unwrap()),
            };
            values.push(value);
        }

        // Σ_T α^{s_T} Z⁻¹_T H_T - Q, where H_T is Horner's rule at α over the
        // constraints of type T, and s_T the index of its first constraint.
        let tail = 2 * NUM_MAIN + 2 * NUM_AUX + Challenges::COUNT;
        let alpha = Affine::var(tail);
        let types = [
            AIR_CIRCUIT.initial,
            AIR_CIRCUIT.consistency,
            AIR_CIRCUIT.transition,
            AIR_CIRCUIT.terminal,
        ];
        let mut sum = Affine::constant(bfe!(0));
        let mut start = 0;
        for (k, constraints) in types.into_iter().enumerate() {
            let mut horner = Affine::constant(bfe!(0));
            for &c in constraints.iter().rev() {
                let shifted = b.mul(horner, alpha);
                horner = b.add(shifted, values[c]);
            }
            let zerofier_inverse = Affine::var(tail + 1 + k);
            let term = b.mul(horner, zerofier_inverse);
            let power = b.pow(alpha, start);
            let term = b.mul(power, term);
            sum = b.add(sum, term);
            start += constraints.len();
        }
        let quotient_value = Affine::var(tail + 5);
        let result = b.sub(sum, quotient_value);
        b.assert_zero(result);

        if let Some(shape) = shape {
            super::deferred::gates(&mut b, shape, NUM_CIRCUIT_INPUTS);
        }

        // The input cells beyond the input hold the variable `zero`, which
        // this gate sets to 0. Otherwise they would be free, and a free cell
        // of copy j at input index t ≥ num_inputs would enter the input
        // accumulator with the power r^(3m·j + t), for m input rows.
        let zero = b.num_vars;
        b.num_vars += 1;
        b.assert_zero(Affine::var(zero));

        let circuit = Self {
            log2_n,
            num_input_rows,
            num_inputs,
            gates: b.gates,
            num_vars: b.num_vars,
            zero,
        };
        assert!(
            circuit.num_rows() <= circuit.n(),
            "{} rows do not fit into 2^{log2_n}",
            circuit.num_rows()
        );
        circuit
    }

    /// The number of gates.
    pub fn num_gates(&self) -> usize {
        self.gates.len()
    }

    /// The gates that do not hold for the witness of `inputs`.
    pub fn failing_gates(&self, inputs: &[XFieldElement]) -> Vec<usize> {
        let [a, b, c] = self.wires(inputs);
        let fixed = self.fixed_columns();
        (0..self.gates.len())
            .filter(|&i| {
                let row = self.num_input_rows + i;
                let value = fixed[0][row] * a[row] * b[row]
                    + fixed[1][row] * a[row]
                    + fixed[2][row] * b[row]
                    + fixed[3][row] * c[row]
                    + fixed[4][row];
                !value.is_zero()
            })
            .collect()
    }

    pub fn n(&self) -> usize {
        1 << self.log2_n
    }

    /// The number of rows that are not padding.
    pub fn num_rows(&self) -> usize {
        self.num_input_rows + self.gates.len()
    }

    /// The variable in each position `w·n + row`.
    fn positions(&self) -> Vec<Option<usize>> {
        let n = self.n();
        let mut positions = vec![None; 3 * n];
        for t in 0..3 * self.num_input_rows {
            let (row, w) = input_cell(t, self.num_input_rows);
            positions[w * n + row] = Some(if t < self.num_inputs { t } else { self.zero });
        }
        for (i, gate) in self.gates.iter().enumerate() {
            for (w, &var) in gate.wires.iter().enumerate() {
                positions[w * n + self.num_input_rows + i] = var;
            }
        }
        positions
    }

    /// The nine fixed columns of the circuit on `H`: `q_M, q_L, q_R, q_O,
    /// q_C, q_in` and the labels `σ_a, σ_b, σ_c`.
    pub fn fixed_columns(&self) -> [Vec<BFieldElement>; 9] {
        let n = self.n();
        let mut columns: [Vec<BFieldElement>; 9] = std::array::from_fn(|_| vec![bfe!(0); n]);
        columns[5][..self.num_input_rows].fill(bfe!(1));
        for (i, gate) in self.gates.iter().enumerate() {
            for (k, &q) in gate.q.iter().enumerate() {
                columns[k][self.num_input_rows + i] = q;
            }
        }

        // Each position goes to the next position of the same variable.
        let omega = BFieldElement::primitive_root_of_unity(n as u64).unwrap();
        let label = |p: usize| {
            bfe!(COSET_GENERATOR).mod_pow((p / n) as u64) * omega.mod_pow((p % n) as u64)
        };
        let positions = self.positions();
        let mut cycles = vec![vec![]; self.num_vars];
        for (p, var) in positions.iter().enumerate() {
            match var {
                Some(v) => cycles[*v].push(p),
                None => columns[6 + p / n][p % n] = label(p),
            }
        }
        for cycle in cycles {
            for (i, &p) in cycle.iter().enumerate() {
                let next = cycle[(i + 1) % cycle.len()];
                columns[6 + p / n][p % n] = label(next);
            }
        }
        columns
    }

    /// The wires `a, b, c` of the circuit on `inputs`, on `H`.
    pub fn wires(&self, inputs: &[XFieldElement]) -> [Vec<XFieldElement>; 3] {
        assert_eq!(self.num_inputs, inputs.len());
        let mut vars = inputs.to_vec();
        vars.resize(self.num_vars, xfe!(0));
        for gate in &self.gates {
            let [q_m, q_l, q_r, q_o, q_c] = gate.q;
            let value = |w: Option<usize>| w.map_or(xfe!(0), |v| vars[v]);
            let [a, b, c] = gate.wires.map(value);
            match gate.assign {
                Assign::Output => {
                    vars[gate.wires[2].unwrap()] = q_m * a * b + q_l * a + q_r * b + q_c;
                }
                Assign::Inverse { coef, cst } => {
                    let x = coef * a + cst;
                    let num = -(q_o * c + q_c);
                    vars[gate.wires[1].unwrap()] = if x.is_zero() { xfe!(0) } else { num / x };
                }
                Assign::Check => {}
            }
        }
        let n = self.n();
        let positions = self.positions();
        std::array::from_fn(|w| {
            (0..n)
                .map(|row| positions[w * n + row].map_or(xfe!(0), |v| vars[v]))
                .collect()
        })
    }
}

/// A PLONK proof for the AIR relations of two inner proofs: the roots that
/// the secret input supplies, the values that memory holds, and the
/// witnesses of the three obligations.
#[derive(Debug, Clone)]
pub struct PlonkProof {
    /// The blinder of each copy, which memory holds in the records.
    pub blinders: [XFieldElement; COPIES],
    pub root_w: Digest,
    pub root_z: Digest,
    pub values: Vec<XFieldElement>,
    pub witnesses: [ObligationWitness; 3],
}

impl PlonkProof {
    /// The tokens of the secret input that [`PlonkChecks`] reads.
    pub fn tokens(&self) -> Vec<BFieldElement> {
        [self.root_w, self.root_z]
            .iter()
            .flat_map(|d| d.values().into_iter().rev())
            .collect()
    }
}

/// The columns of the fixed tuple `P` of the circuits of the two copies:
/// the selectors and labels of each copy, then `q_in`; of copy 0 alone if
/// the circuits are equal, as they are for equal keys.
pub fn fixed_tuple(circuits: [&Circuit; COPIES]) -> Vec<Vec<BFieldElement>> {
    let columns = circuits.map(Circuit::fixed_columns);
    assert!(
        columns.iter().all(|c| c[5] == columns[0][5]),
        "the input rows differ"
    );
    let copies = if columns[0] == columns[1] { 1 } else { COPIES };
    let mut tuple = vec![];
    for c in &columns[..copies] {
        tuple.extend([0, 1, 2, 3, 4, 6, 7, 8].map(|k| c[k].clone()));
    }
    tuple.push(columns[0][5].clone());
    debug_assert!([P_WIDTH, P_WIDTH_EQUAL].contains(&tuple.len()));
    tuple
}

/// The witness of the obligation of the fixed tuple `P`.
pub fn fixed_witness(snippet: &PlonkChecks, circuits: [&Circuit; COPIES]) -> ObligationWitness {
    let domain = ArithmeticDomain::of_length(circuits[0].n()).unwrap();
    let coefficients = fixed_tuple(circuits)
        .iter()
        .map(|column| {
            let lifted = column.iter().map(|&c| c.lift()).collect_vec();
            domain.interpolate(&lifted).into_coefficients()
        })
        .collect();
    witness(snippet, coefficients, 1)
}

fn witness(
    snippet: &PlonkChecks,
    coefficients: Vec<Vec<XFieldElement>>,
    num_points: usize,
) -> ObligationWitness {
    ObligationWitness {
        coefficients,
        domain_offset: snippet.domain_offset,
        log2_domain_length: snippet.log2_domain_length,
        points: vec![xfe!(0); num_points],
    }
}

fn root(witness: &ObligationWitness) -> Digest {
    let codewords = witness.codewords().unwrap();
    ObligationWitness::merkle_tree(&codewords, codewords[0].len())
        .unwrap()
        .root()
}

/// The root of the obligation of the fixed tuple, an entry of the table of
/// [`PlonkChecks`].
pub fn fixed_root(snippet: &PlonkChecks, circuits: [&Circuit; COPIES]) -> Digest {
    root(&fixed_witness(snippet, circuits))
}

/// The input of one copy: the input of the AIR relation, the cells of the
/// deferred checks, and the binding words, as the record holds them.
#[derive(Debug, Clone)]
pub struct CopyInput {
    pub air: Vec<XFieldElement>,
    pub cells: Vec<XFieldElement>,
    pub binding: [BFieldElement; 10],
}

impl CopyInput {
    /// The input of the AIR relation alone, with the binding words of
    /// [`AirInputs::binding_words`]. These are not the words that a record
    /// of `StarkVerify` holds at `record::BINDING`, so a proof for such a
    /// record takes its binding words from the record instead.
    pub fn of_air(inputs: &AirInputs) -> Self {
        Self {
            air: inputs.inputs(),
            cells: vec![],
            binding: inputs.binding_words(),
        }
    }

    /// The input of the circuit, with `blinder`.
    fn with_blinder(&self, blinder: XFieldElement) -> Vec<XFieldElement> {
        [self.air.clone(), vec![blinder], self.cells.clone()].concat()
    }
}

/// Prove that the circuits hold for the inputs, with the blinding drawn from
/// `seed`.
pub fn prove(
    snippet: &PlonkChecks,
    circuits: [&Circuit; COPIES],
    inputs: [&CopyInput; COPIES],
    seed: [u8; 32],
) -> PlonkProof {
    let mut rng = StdRng::from_seed(seed);
    let blinders: [XFieldElement; COPIES] = std::array::from_fn(|_| rng.random());
    let n = circuits[0].n();
    assert_eq!(n, circuits[1].n());
    let m = circuits[0].num_input_rows;
    let h = ArithmeticDomain::of_length(n).unwrap();
    let omega = h.generator();
    let g = bfe!(COSET_GENERATOR);
    let fixed = fixed_tuple(circuits);
    // the columns of `fixed`: selector `k` and label `w` of copy `j`, `q_in`;
    // copy 1 has those of copy 0 if `fixed` has one copy
    let pj = |j: usize| if fixed.len() == P_WIDTH { j } else { 0 };
    let sel = |j: usize, k: usize| P_COPY_WIDTH * pj(j) + k;
    let lab = |j: usize, w: usize| P_COPY_WIDTH * pj(j) + 5 + w;
    let q_in = fixed.len() - 1;

    // the polynomial with values `values` on H, plus a random multiple of
    // X^n - 1
    let mut blinded = |values: &[XFieldElement]| {
        let mut coefficients = h.interpolate(values).into_coefficients();
        coefficients.resize(n + NUM_BLINDING_COEFFICIENTS, xfe!(0));
        for i in 0..NUM_BLINDING_COEFFICIENTS {
            let b: XFieldElement = rng.random();
            coefficients[i] -= b;
            coefficients[n + i] += b;
        }
        coefficients
    };

    let mut sponge = Tip5::init();
    for input in inputs {
        sponge.absorb(input.binding);
    }
    let mut blinder_words = [bfe!(0); 10];
    for (j, b) in blinders.iter().enumerate() {
        blinder_words[3 * j..3 * j + 3].copy_from_slice(&b.coefficients);
    }
    sponge.absorb(blinder_words);
    let mut absorb_root = |root: Digest| {
        let mut words = [bfe!(0); 10];
        words[..5].copy_from_slice(&root.values());
        sponge.absorb(words);
        let squeezed = sponge.squeeze();
        let xfe = |i: usize| XFieldElement::new([squeezed[i], squeezed[i + 1], squeezed[i + 2]]);
        [xfe(0), xfe(3), xfe(6)]
    };

    // round 1: wires
    let wires: [_; COPIES] =
        std::array::from_fn(|j| circuits[j].wires(&inputs[j].with_blinder(blinders[j])));
    let wire_values = wires.iter().flatten().collect_vec();
    let w_coefficients = wire_values.iter().map(|v| blinded(v)).collect_vec();
    let w_witness = witness(snippet, w_coefficients, 1);
    let root_w = root(&w_witness);
    let [beta, gamma, r] = absorb_root(root_w);

    // round 2: accumulators and quotients
    let ids = (0..3 * COPIES).map(|w| g.mod_pow(w as u64)).collect_vec();
    let delta = g.mod_pow(3);
    let mut z = vec![xfe!(1); n];
    let mut s = vec![xfe!(0); n];
    let rho = r.mod_pow_u64(3 * m as u64);
    let powers_of_rho = (0..COPIES as u32).map(|j| rho.mod_pow_u32(j)).collect_vec();
    let r3 = r * r * r;
    let mut omega_i = bfe!(1);
    for i in 0..n - 1 {
        let mut num = xfe!(1);
        let mut den = xfe!(1);
        for (j, copy) in wires.iter().enumerate() {
            for (w, wire) in copy.iter().enumerate() {
                num *= wire[i] + beta * ids[w + 3 * j] * omega_i + gamma;
                den *= wire[i] + beta * delta.mod_pow(j as u64) * fixed[lab(j, w)][i] + gamma;
            }
        }
        z[i + 1] = z[i] * num / den;
        let rows = wires
            .iter()
            .zip(&powers_of_rho)
            .map(|(copy, &p)| p * (r * r * copy[0][i] + r * copy[1][i] + copy[2][i]))
            .sum::<XFieldElement>();
        s[i + 1] = s[i] + fixed[q_in][i] * ((r3 - bfe!(1)) * s[i] + rows);
        omega_i *= omega;
    }
    assert_eq!(xfe!(1), {
        // z wraps around: the product of the last row's factors is 1
        let i = n - 1;
        let mut ratio = z[i];
        for (j, copy) in wires.iter().enumerate() {
            for (w, wire) in copy.iter().enumerate() {
                ratio *= (wire[i] + beta * ids[w + 3 * j] * omega_i + gamma)
                    / (wire[i] + beta * delta.mod_pow(j as u64) * fixed[lab(j, w)][i] + gamma);
            }
        }
        ratio
    });
    let z_coefficients = blinded(&z);
    let s_coefficients = blinded(&s);
    let v = s[n - 1];

    // the six constraint polynomials on a coset of 8n, divided by X^n - 1
    let big = ArithmeticDomain::of_length(8 * n).unwrap().with_offset(g);
    let on_big =
        |coefficients: &[XFieldElement]| big.evaluate(&Polynomial::new(coefficients.to_vec()));
    let w_big = w_witness
        .coefficients
        .iter()
        .map(|c| on_big(c))
        .collect_vec();
    let p_witness = fixed_witness(snippet, circuits);
    let fixed_coefficients = &p_witness.coefficients;
    let p_big = fixed_coefficients.iter().map(|c| on_big(c)).collect_vec();
    let z_big = on_big(&z_coefficients);
    let s_big = on_big(&s_coefficients);
    let xs = big.values();
    let omega_inverse = omega.inverse();
    let n_bfe = bfe!(n as u64);
    let mut quotients: [Vec<XFieldElement>; 6] = std::array::from_fn(|_| vec![xfe!(0); 8 * n]);
    for (i, &x) in xs.iter().enumerate() {
        let next = (i + 8) % (8 * n);
        let zh = x.mod_pow(n as u64) - bfe!(1);
        let l0 = zh / ((x - bfe!(1)) * n_bfe);
        let ln = zh / ((x - omega_inverse) * n_bfe * omega);
        let wire = |j: usize, w: usize| w_big[3 * j + w][i];
        let p = |k: usize| p_big[k][i];
        let gate = |j: usize| {
            let [a, b, c] = [0, 1, 2].map(|w| wire(j, w));
            p(sel(j, 0)) * a * b
                + p(sel(j, 1)) * a
                + p(sel(j, 2)) * b
                + p(sel(j, 3)) * c
                + p(sel(j, 4))
        };
        let c_g = (0..COPIES)
            .map(|j| r.mod_pow_u32(j as u32) * gate(j))
            .sum::<XFieldElement>();
        let c_z0 = l0 * (z_big[i] - bfe!(1));
        let c_s0 = l0 * s_big[i];
        let c_s2 = ln * (s_big[i] - v);
        let rows = (0..COPIES)
            .map(|j| {
                let [a, b, c] = [0, 1, 2].map(|w| wire(j, w));
                powers_of_rho[j] * (r * r * a + r * b + c)
            })
            .sum::<XFieldElement>();
        let c_s1 = (s_big[next] - s_big[i] - p(q_in) * ((r3 - bfe!(1)) * s_big[i] + rows))
            * (x - omega_inverse);
        let (mut sigma_side, mut id_side) = (z_big[next], z_big[i]);
        for j in 0..COPIES {
            for w in 0..3 {
                let wire = wire(j, w);
                sigma_side *= wire + beta * delta.mod_pow(j as u64) * p(lab(j, w)) + gamma;
                id_side *= wire + beta * ids[w + 3 * j] * x + gamma;
            }
        }
        let c_z1 = sigma_side - id_side;
        let zh_inverse = zh.inverse();
        for (q, c) in quotients
            .iter_mut()
            .zip([c_g, c_z0, c_z1, c_s0, c_s1, c_s2])
        {
            q[i] = c * zh_inverse;
        }
    }
    let z_columns = [z_coefficients, s_coefficients]
        .into_iter()
        .chain(
            quotients
                .iter()
                .map(|q| big.interpolate(q).into_coefficients()),
        )
        .collect_vec();
    let z_witness = witness(snippet, z_columns, 2);
    let root_z = root(&z_witness);
    let [zeta, _, _] = absorb_root(root_z);

    // round 3: values
    let zeta_next = zeta * omega;
    let evaluate = |witness: &ObligationWitness, x: XFieldElement| {
        witness
            .polynomials()
            .iter()
            .map(|p| p.evaluate(x))
            .collect_vec()
    };
    // the values of P in the layout of `val`, copy 1 repeating copy 0 if
    // `P` has one copy
    let p = evaluate(&p_witness, zeta);
    let p = match p.len() {
        P_WIDTH => p,
        _ => [&p[..P_COPY_WIDTH], &p[..P_COPY_WIDTH], &p[P_COPY_WIDTH..]].concat(),
    };
    let values = [
        evaluate(&w_witness, zeta),
        evaluate(&z_witness, zeta),
        evaluate(&z_witness, zeta_next),
        p,
    ]
    .concat();
    debug_assert_eq!(val::COUNT, values.len());

    let with_points = |w: ObligationWitness, points| ObligationWitness { points, ..w };
    PlonkProof {
        blinders,
        root_w,
        root_z,
        values,
        witnesses: [
            with_points(w_witness, vec![zeta]),
            with_points(z_witness, vec![zeta, zeta_next]),
            with_points(p_witness, vec![zeta]),
        ],
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn blinding_covers_the_revealed_points_of_every_padded_height() {
        let stark = Stark::default();
        for log2_padded_height in 8..=28 {
            let ldt = stark.ldt(1 << log2_padded_height).unwrap();
            let revealed = 2 * ldt.num_first_round_queries() + 3;
            assert!(revealed < NUM_BLINDING_COEFFICIENTS, "{log2_padded_height}");
        }
    }

    #[test]
    fn gates_and_wiring_hold_on_random_inputs_that_satisfy_nothing() {
        // the last gate asserts the relation; all others hold for any input
        let circuit = Circuit::new(14);
        println!(
            "{} input rows, {} gates, {} rows of 2^14",
            circuit.num_input_rows,
            circuit.gates.len(),
            circuit.num_rows()
        );
        let mut rng = StdRng::seed_from_u64(0);
        let inputs = (0..NUM_CIRCUIT_INPUTS).map(|_| rng.random()).collect_vec();
        let [a, b, c] = circuit.wires(&inputs);
        let fixed = circuit.fixed_columns();
        let n = circuit.n();
        for row in 0..n - 1 {
            if row + 2 == circuit.num_rows() {
                continue; // the gate of the relation
            }
            let gate = fixed[0][row] * a[row] * b[row]
                + fixed[1][row] * a[row]
                + fixed[2][row] * b[row]
                + fixed[3][row] * c[row]
                + fixed[4][row];
            assert!(gate.is_zero(), "row {row}");
        }

        // the wiring: every position has the value of the position its label
        // names
        let omega = BFieldElement::primitive_root_of_unity(n as u64).unwrap();
        let positions = (0..3)
            .flat_map(|w| (0..n).map(move |row| (w, row)))
            .map(|(w, row)| {
                (
                    bfe!(COSET_GENERATOR).mod_pow(w as u64) * omega.mod_pow(row as u64),
                    (w, row),
                )
            })
            .collect::<std::collections::HashMap<_, _>>();
        let wires = [a, b, c];
        for w in 0..3 {
            for row in 0..n {
                let (w2, row2) = positions[&fixed[6 + w][row]];
                assert_eq!(wires[w][row], wires[w2][row2]);
            }
        }

        // every input cell beyond the input is in the cycle of the zero gate
        let zero_gate_row = circuit.num_rows() - 1;
        assert_eq!(fixed[1][zero_gate_row], bfe!(1));
        for t in NUM_CIRCUIT_INPUTS..3 * circuit.num_input_rows {
            let (row, w) = input_cell(t, circuit.num_input_rows);
            let mut p = (w, row);
            let mut reaches_zero_gate = false;
            for _ in 0..3 * n {
                p = positions[&fixed[6 + p.0][p.1]];
                reaches_zero_gate |= p == (0, zero_gate_row);
                if p == (w, row) {
                    break;
                }
            }
            assert!(reaches_zero_gate, "input cell {t}");
        }
    }
}
