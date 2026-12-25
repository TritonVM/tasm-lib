//! The checks that the two-to-one verifier V₂ performs for one PLONK proof of
//! the AIR relation of its `k = 2` inner proofs, with the copies of the
//! circuit side by side (`specs/plonk-air-evaluation.md` in
//! triton-autoresearch).
//!
//! The snippet squeezes the challenges, computes the Horner value `v` of the
//! inputs, checks the six constraints at `ζ`, and writes the three evaluation
//! obligations `W` at `ζ`, `Z` at `ζ` and `ζω`, and `P` at `ζ`.

use triton_vm::obligation::Obligation;
use triton_vm::prelude::*;
use twenty_first::math::traits::PrimitiveRootOfUnity;

use super::air_inputs::NUM_AUX;
use super::air_inputs::NUM_CIRCUIT_INPUTS;
use super::air_inputs::NUM_MAIN;
use super::air_inputs::NUM_TAIL;
use super::air_inputs::record;
use crate::array::horner_rows::write_alpha_powers;
use crate::prelude::*;

/// The number of copies of the circuit.
pub const COPIES: usize = 2;

/// The width of the wire tuple `W`.
pub const W_WIDTH: usize = 3 * COPIES;

/// The width of `Z = (z, s, t_G, t_z0, t_z1, t_s0, t_s1, t_s2)`.
pub const Z_WIDTH: usize = 8;

/// The width of `P = (q_M, q_L, q_R, q_O, q_C, q_in, σ_a, σ_b, σ_c)`.
pub const P_WIDTH: usize = 9;

/// The generator of `𝔽^×` whose powers `g^0, …, g^5` are the labels
/// `μ_w δ^j` of the wires, with `μ_w = g^w` and `δ = g^3`.
pub const COSET_GENERATOR: u64 = 7;

/// Index of each value in the list of values: `W(ζ)`, `Z(ζ)`, `Z(ζω)`,
/// `P(ζ)`.
pub mod val {
    pub const fn wire(j: usize, w: usize) -> usize {
        3 * j + w
    }
    pub const Z: usize = super::W_WIDTH;
    pub const S: usize = Z + 1;
    pub const T_G: usize = Z + 2;
    pub const T_Z0: usize = Z + 3;
    pub const T_Z1: usize = Z + 4;
    pub const T_S0: usize = Z + 5;
    pub const T_S1: usize = Z + 6;
    pub const T_S2: usize = Z + 7;
    pub const Z_NEXT: usize = Z + super::Z_WIDTH;
    pub const S_NEXT: usize = Z_NEXT + 1;
    pub const P: usize = Z_NEXT + super::Z_WIDTH;
    pub const Q_M: usize = P;
    pub const Q_L: usize = P + 1;
    pub const Q_R: usize = P + 2;
    pub const Q_O: usize = P + 3;
    pub const Q_C: usize = P + 4;
    pub const Q_IN: usize = P + 5;
    pub const fn sigma(w: usize) -> usize {
        P + 6 + w
    }
    pub const COUNT: usize = P + super::P_WIDTH;
}

/// Extension-field slots of the static scratch memory.
mod slot {
    pub const BETA: usize = 0;
    pub const GAMMA: usize = 1;
    /// `r`, `r²`, `r³` and one word slot for `x_horner3`, in this order.
    pub const R: usize = 2;
    pub const R2: usize = 3;
    pub const R3: usize = 4;
    /// Slot 5 is scratch for `x_horner3`; slots 6 to 9 take the rest of
    /// the squeeze for `ζ`.
    pub const ZETA: usize = 6;
    pub const ZETA_NEXT: usize = 10;
    pub const ROOT_W: usize = 11;
    pub const ROOT_Z: usize = 13;
    pub const V: usize = 15;
    pub const RHO: usize = 16;
    pub const ZH: usize = 17;
    pub const L0: usize = 18;
    pub const LN: usize = 19;
    pub const BETA_ZETA: usize = 20;
    pub const COUNT: usize = 21;
}

const ERROR_ID: usize = 720;

/// The PLONK checks of V₂ for one proof of two AIR relations.
///
/// ```text
/// BEFORE: _ *record0 *record1 *values
/// AFTER:  _
/// ```
///
/// `*record_i` is the [record](super::air_inputs::record) of inner proof
/// `i`, and `*values` points to the [`val::COUNT`] values of the
/// obligations, extension-field elements. Copy `i` of the circuit has the
/// input of the AIR relation of inner proof `i` followed by the blinder of
/// the record, [`NUM_CIRCUIT_INPUTS`] elements.
/// The roots of `W` and `Z` come from the secret input, each as 5
/// individual tokens in reverse.
#[derive(Debug, Clone, Eq, PartialEq, Hash)]
pub struct PlonkChecks {
    pub log2_n: u32,
    pub log2_domain_length: u32,
    pub domain_offset: BFieldElement,
    /// The degree bound `d_y` of the batched DEEP word.
    pub degree_bound_dy: u32,
    pub root_p: Digest,
}

/// Where one word of the obligation stream comes from.
#[derive(Debug, Copy, Clone, Eq, PartialEq)]
enum Source {
    Constant(BFieldElement),
    Static(usize),
    Value(usize),
}

impl PlonkChecks {
    fn n(&self) -> u64 {
        1 << self.log2_n
    }

    fn omega(&self) -> BFieldElement {
        BFieldElement::primitive_root_of_unity(self.n()).unwrap()
    }

    /// The obligations, for given roots, point and values.
    pub fn obligations(
        &self,
        root_w: Digest,
        root_z: Digest,
        zeta: XFieldElement,
        values: &[XFieldElement],
    ) -> Vec<Obligation> {
        let obligation =
            |root, width: usize, points: Vec<XFieldElement>, values: &[_]| Obligation {
                root,
                domain_offset: self.domain_offset,
                log2_domain_length: self.log2_domain_length,
                degree_bound: self.degree_bound_dy + points.len() as u32,
                width: width as u32,
                points,
                values: values.to_vec(),
            };
        let zeta_next = zeta * self.omega();
        vec![
            obligation(root_w, W_WIDTH, vec![zeta], &values[..val::Z]),
            obligation(
                root_z,
                Z_WIDTH,
                vec![zeta, zeta_next],
                &values[val::Z..val::P],
            ),
            obligation(self.root_p, P_WIDTH, vec![zeta], &values[val::P..]),
        ]
    }

    /// The source of every word of the obligation stream, found by encoding
    /// obligations whose variable words are distinct markers.
    fn stream_sources(&self) -> Vec<Source> {
        const MARKER: u64 = 1 << 40;
        let mut sources = vec![];
        let mut mark = |source| {
            sources.push(source);
            bfe!(MARKER + sources.len() as u64 - 1)
        };
        let mut words = |first: usize, len: usize| {
            (first..first + len)
                .map(|a| mark(Source::Static(a)))
                .collect::<Vec<_>>()
        };
        let root_w = Digest::new(words(3 * slot::ROOT_W, 5).try_into().unwrap());
        let root_z = Digest::new(words(3 * slot::ROOT_Z, 5).try_into().unwrap());
        let zeta = XFieldElement::new(words(3 * slot::ZETA, 3).try_into().unwrap());
        let zeta_next = XFieldElement::new(words(3 * slot::ZETA_NEXT, 3).try_into().unwrap());
        let values = (0..val::COUNT)
            .map(|t| XFieldElement::new(std::array::from_fn(|i| mark(Source::Value(3 * t + i)))))
            .collect::<Vec<_>>();
        let mut obligations = self.obligations(root_w, root_z, zeta, &values);
        obligations[1].points[1] = zeta_next;

        Obligation::stream(&obligations)
            .into_iter()
            .map(|word| match word.value().checked_sub(MARKER) {
                Some(id) if (id as usize) < sources.len() => sources[id as usize],
                _ => Source::Constant(word),
            })
            .collect()
    }
}

/// Straight-line code on extension-field elements, with the depth of the
/// stack above `*values` known at every instruction.
struct Builder {
    code: String,
    depth: usize,
    scratch: BFieldElement,
}

impl Builder {
    fn emit(&mut self, code: &str, delta: isize) {
        self.code.push_str(code);
        self.code.push('\n');
        self.depth = self.depth.checked_add_signed(delta).unwrap();
    }

    fn addr(&self, word: usize) -> BFieldElement {
        self.scratch + bfe!(word as u64)
    }

    fn ld(&mut self, slot: usize) {
        let a = self.addr(3 * slot + 2);
        self.emit(&format!("push {a} read_mem 3 pop 1"), 3);
    }

    fn ldv(&mut self, value: usize) {
        let d = self.depth;
        self.emit(
            &format!("dup {d} addi {} read_mem 3 pop 1", 3 * value + 2),
            3,
        );
    }

    fn st(&mut self, slot: usize) {
        let a = self.addr(3 * slot);
        self.emit(&format!("push {a} write_mem 3 pop 1"), -3);
    }

    fn mul(&mut self) {
        self.emit("xx_mul", -3);
    }

    fn add(&mut self) {
        self.emit("xx_add", -3);
    }

    /// `_ [x] [y] → _ [x - y]`
    fn sub(&mut self) {
        self.emit("push -1 xb_mul xx_add", -3);
    }

    fn mulc(&mut self, c: BFieldElement) {
        self.emit(&format!("push {} xb_mul", c.value()), 0);
    }

    fn addc(&mut self, c: BFieldElement) {
        self.emit(&format!("push {} add", c.value()), 0);
    }

    fn square(&mut self) {
        self.emit("dup 2 dup 2 dup 2 xx_mul", 0);
    }

    fn invert(&mut self) {
        self.emit("x_invert", 0);
    }

    /// `_ [c] → _`, asserting `c = t_C·(ζ^n - 1)` for the value `t_C`.
    fn check(&mut self, quotient: usize) {
        self.ldv(quotient);
        self.ld(slot::ZH);
        self.mul();
        self.sub();
        let assert = format!("push 0 eq assert error_id {ERROR_ID} ");
        self.emit(&assert.repeat(3), -3);
    }

    /// `_ → _ [x^e]` for `x` in `slot`.
    fn pow(&mut self, slot: usize, e: u64) {
        assert!(e > 0);
        self.ld(slot);
        for bit in (0..e.ilog2()).rev() {
            self.square();
            if e >> bit & 1 == 1 {
                self.ld(slot);
                self.mul();
            }
        }
    }
}

impl BasicSnippet for PlonkChecks {
    fn parameters(&self) -> Vec<(DataType, String)> {
        ["*record0", "*record1", "*values"]
            .map(|name| (DataType::VoidPointer, name.to_owned()))
            .to_vec()
    }

    fn return_values(&self) -> Vec<(DataType, String)> {
        vec![]
    }

    fn entrypoint(&self) -> String {
        "tasmlib_verifier_plonk_checks".to_owned()
    }

    fn code(&self, library: &mut Library) -> Vec<LabelledInstruction> {
        let scratch = library.kmalloc(3 * slot::COUNT as u32).write_address();
        let mut b = Builder {
            code: String::new(),
            depth: 0,
            scratch,
        };
        let s = |slot: usize| scratch + bfe!(3 * slot as u64);
        let one = bfe!(1);
        let g = bfe!(COSET_GENERATOR);
        let omega = self.omega();
        let n = bfe!(self.n());

        // Challenges. Only the inner proofs' DEEP weights bind the input.
        let read_root = |slot| {
            format!(
                "push 0 push 0 push 0 push 0 push 0 divine 5
                 dup 4 dup 4 dup 4 dup 4 dup 4 push {} write_mem 5 pop 1
                 sponge_absorb sponge_squeeze",
                s(slot)
            )
        };
        let binding = record::BINDING;
        let blinder = record::BLINDER + 2;
        let transcript = format!(
            "// _ *record0 *record1 *values
             sponge_init
             push 0 push 0 push 0 push 0 dup 6 addi {binding} sponge_absorb_mem pop 1
             dup 5 addi {binding} sponge_absorb_mem pop 5
             push 0 push 0 push 0 push 0
             dup 5 addi {blinder} read_mem 3 pop 1
             dup 9 addi {blinder} read_mem 3 pop 1
             sponge_absorb
             {}
             push {} write_mem 5 write_mem 5 pop 1
             {}
             push {} write_mem 5 write_mem 5 pop 1",
            read_root(slot::ROOT_W),
            s(slot::BETA),
            read_root(slot::ROOT_Z),
            s(slot::ZETA),
        );

        // v = Σ_t x0[t] r^t + r^N Σ_t x1[t] r^t by Horner's rule, over the
        // input of copy 1 and then of copy 0, each from its last element: the
        // tail in the record, then the four rows from the next auxiliary row
        // to the current main row, through the record's pointers.
        let head = |len: usize| {
            "read_mem 3 place 6 pick 5 pick 5 pick 5 dup 9 dup 9 dup 9 xx_mul xx_add pick 3 "
                .repeat(len % 3)
        };
        let steps = |len: usize| "x_horner3 ".repeat(len / 3);
        let region = |start: String, len: usize| {
            format!(
                "{start} addi {} {} {} pop 1\n",
                3 * len - 1,
                head(len),
                steps(len)
            )
        };
        // _ *record at st15
        let tail = record::TAIL;
        let rows = [NUM_AUX, NUM_MAIN, NUM_AUX, NUM_MAIN];
        let copy = region(format!("dup 15 addi {tail}"), NUM_TAIL + 1)
            + &rows
                .iter()
                .enumerate()
                .map(|(i, &len)| {
                    let pointer = record::ROW_POINTERS + i;
                    region(format!("dup 15 addi {pointer} read_mem 1 pop 1"), len)
                })
                .collect::<String>();
        let horner = format!(
            "pick 2 pick 2
             push {ws} {alpha_powers}
             // _ *values *record0 *record1 *ws
             addi 11 read_mem 5 read_mem 5 read_mem 2 pop 1
             push 0 push 0 push 0
             // _ *values *record0 *record1 g g g [r³] [r²] [r] [acc]
             {copy}
             pick 15 pop 1
             {copy}
             pick 15 pop 1
             place 14 place 14 place 14 pop 5 pop 5 pop 2
             push {v} write_mem 3 pop 1",
            ws = s(slot::R),
            alpha_powers = write_alpha_powers()
                .iter()
                .map(|i| i.to_string())
                .collect::<Vec<_>>()
                .join(" "),
            v = s(slot::V),
        );
        b.code = transcript + "\n" + &horner + "\n";

        b.pow(slot::R, NUM_CIRCUIT_INPUTS as u64);
        b.st(slot::RHO);
        b.ld(slot::ZETA);
        b.mulc(omega);
        b.st(slot::ZETA_NEXT);
        b.ld(slot::BETA);
        b.ld(slot::ZETA);
        b.mul();
        b.st(slot::BETA_ZETA);

        // ζ^n - 1, L_0(ζ) = (ζ^n - 1)/(n(ζ - 1)),
        // L_{n-1}(ζ) = (ζ^n - 1)/(nω(ζ - ω^{-1}))
        b.ld(slot::ZETA);
        for _ in 0..self.log2_n {
            b.square();
        }
        b.addc(-one);
        b.st(slot::ZH);
        b.ld(slot::ZETA);
        b.addc(-one);
        b.mulc(n);
        b.invert();
        b.ld(slot::ZH);
        b.mul();
        b.st(slot::L0);
        b.ld(slot::ZETA);
        b.addc(-omega.inverse());
        b.mulc(n * omega);
        b.invert();
        b.ld(slot::ZH);
        b.mul();
        b.st(slot::LN);

        // C_G = G_0 + r·G_1
        for j in (0..COPIES).rev() {
            let [a, bb, c] = [0, 1, 2].map(|w| val::wire(j, w));
            b.ldv(val::Q_M);
            b.ldv(a);
            b.mul();
            b.ldv(bb);
            b.mul();
            for (q, w) in [(val::Q_L, a), (val::Q_R, bb), (val::Q_O, c)] {
                b.ldv(q);
                b.ldv(w);
                b.mul();
                b.add();
            }
            b.ldv(val::Q_C);
            b.add();
            if j > 0 {
                b.ld(slot::R);
                b.mul();
            } else {
                b.add();
            }
        }
        b.check(val::T_G);

        // C_z0 = L_0 (z - 1), C_s0 = L_0 s, C_s2 = L_{n-1} (s - v)
        b.ldv(val::Z);
        b.addc(-one);
        b.ld(slot::L0);
        b.mul();
        b.check(val::T_Z0);
        b.ldv(val::S);
        b.ld(slot::L0);
        b.mul();
        b.check(val::T_S0);
        b.ldv(val::S);
        b.ld(slot::V);
        b.sub();
        b.ld(slot::LN);
        b.mul();
        b.check(val::T_S2);

        // C_s1 = (s(ζω) - s - q_in((r³ - 1)s + Σ_j ρ_j (r² a_j + r b_j + c_j)))
        //        · (ζ - ω^{-1})
        b.ldv(val::S_NEXT);
        b.ldv(val::S);
        b.sub();
        b.ld(slot::R3);
        b.addc(-one);
        b.ldv(val::S);
        b.mul();
        for j in (0..COPIES).rev() {
            b.ld(slot::R2);
            b.ldv(val::wire(j, 0));
            b.mul();
            b.ld(slot::R);
            b.ldv(val::wire(j, 1));
            b.mul();
            b.add();
            b.ldv(val::wire(j, 2));
            b.add();
            if j > 0 {
                b.ld(slot::RHO);
                b.mul();
            }
            b.add();
        }
        b.ldv(val::Q_IN);
        b.mul();
        b.sub();
        b.ld(slot::ZETA);
        b.addc(-omega.inverse());
        b.mul();
        b.check(val::T_S1);

        // C_z1 = z(ζω) Π (w_j + β δ^j σ_w + γ) - z(ζ) Π (w_j + β μ_w δ^j ζ + γ)
        b.ldv(val::Z_NEXT);
        for j in 0..COPIES {
            for w in 0..3 {
                b.ld(slot::BETA);
                b.ldv(val::sigma(w));
                b.mul();
                if j > 0 {
                    b.mulc(g.mod_pow(3 * j as u64));
                }
                b.ldv(val::wire(j, w));
                b.add();
                b.ld(slot::GAMMA);
                b.add();
                b.mul();
            }
        }
        b.ldv(val::Z);
        for j in 0..COPIES {
            for w in 0..3 {
                b.ld(slot::BETA_ZETA);
                b.mulc(g.mod_pow((w + 3 * j) as u64));
                b.ldv(val::wire(j, w));
                b.add();
                b.ld(slot::GAMMA);
                b.add();
                b.mul();
            }
        }
        b.sub();
        b.check(val::T_Z1);
        assert_eq!(0, b.depth);

        // the obligations
        let sources = self.stream_sources();
        let follows = |a: Source, c: Source, t: usize| match (a, c) {
            (Source::Constant(_), Source::Constant(_)) => true,
            (Source::Static(a), Source::Static(c)) | (Source::Value(a), Source::Value(c)) => {
                c == a + t
            }
            _ => false,
        };
        let mut i = 0;
        while i < sources.len() {
            let run = (0..5)
                .take_while(|&t| i + t < sources.len() && follows(sources[i], sources[i + t], t))
                .count();
            let code = match sources[i] {
                Source::Constant(_) => (i..i + run)
                    .rev()
                    .map(|t| match sources[t] {
                        Source::Constant(c) => format!("push {} ", c.value()),
                        _ => unreachable!(),
                    })
                    .collect::<String>(),
                Source::Static(a) => format!("push {} read_mem {run} pop 1", b.addr(a + run - 1)),
                // `*values` is on top while the obligations are written
                Source::Value(a) => format!("dup 0 addi {} read_mem {run} pop 1", a + run - 1),
            };
            b.emit(&format!("{code} write_pcs {run}"), 0);
            i += run;
        }

        let code = b.code;
        triton_asm!(
            {self.entrypoint()}:
                {code}
                pop 1
                return
        )
    }
}

#[cfg(test)]
mod tests {
    use rand::prelude::*;
    use twenty_first::math::traits::ModPowU32;
    use twenty_first::prelude::Sponge;
    use twenty_first::prelude::Tip5;

    use super::*;
    use crate::test_helpers::prepend_program_with_stack_setup;

    const RECORDS: [u64; 2] = [100_000, 200_000];
    const ROWS: u64 = 300_000;
    const VALUES: u64 = 50_000;

    /// The address of row `k` (0: next aux, 1: next main, 2: current aux,
    /// 3: current main) of copy `j`.
    fn row_address(j: usize, k: usize) -> u64 {
        ROWS + 10_000 * (4 * j + k) as u64
    }

    /// The address of input `t` of copy `j`, in the order of the input.
    fn input_address(j: usize, t: usize) -> u64 {
        let ends = [NUM_MAIN, NUM_AUX, NUM_MAIN, NUM_AUX];
        let mut t = t;
        for (k, len) in ends.into_iter().enumerate() {
            if t < len {
                return row_address(j, 3 - k) + 3 * t as u64;
            }
            t -= len;
        }
        RECORDS[j] + (record::TAIL + 3 * t) as u64
    }

    struct Instance {
        snippet: PlonkChecks,
        nd: NonDeterminism,
        obligations: Vec<Obligation>,
    }

    fn write_xfes(
        ram: &mut std::collections::HashMap<BFieldElement, BFieldElement>,
        at: u64,
        xs: &[XFieldElement],
    ) {
        for (t, x) in xs.iter().enumerate() {
            for (i, &c) in x.coefficients.iter().enumerate() {
                ram.insert(bfe!(at + 3 * t as u64 + i as u64), c);
            }
        }
    }

    /// The memory of the records of inputs `x` and binding words `deep`, and
    /// of the values.
    fn memory(
        deep: &[[BFieldElement; 10]],
        x: &[Vec<XFieldElement>],
        values: &[XFieldElement],
    ) -> std::collections::HashMap<BFieldElement, BFieldElement> {
        let mut ram = std::collections::HashMap::new();
        for (j, d) in deep.iter().enumerate() {
            for (t, &w) in d.iter().enumerate() {
                ram.insert(bfe!(RECORDS[j] + (record::BINDING + t) as u64), w);
            }
            for k in 0..4 {
                ram.insert(bfe!(RECORDS[j] + k as u64), bfe!(row_address(j, k)));
            }
            for (t, x) in x[j].iter().enumerate() {
                write_xfes(&mut ram, input_address(j, t), &[*x]);
            }
        }
        write_xfes(&mut ram, VALUES, values);
        ram
    }

    /// An instance whose values satisfy the six checks.
    fn instance(seed: u64) -> Instance {
        let num_inputs = NUM_CIRCUIT_INPUTS;
        let mut rng = StdRng::seed_from_u64(seed);
        let snippet = PlonkChecks {
            log2_n: 14,
            log2_domain_length: 22,
            domain_offset: bfe!(7),
            degree_bound_dy: 1 << 20,
            root_p: rng.random(),
        };
        let deep: [[BFieldElement; 10]; 2] = rng.random();
        let x: [Vec<XFieldElement>; 2] =
            std::array::from_fn(|_| (0..num_inputs).map(|_| rng.random()).collect());
        let (root_w, root_z): (Digest, Digest) = rng.random();

        let mut sponge = Tip5::init();
        sponge.absorb(deep[0]);
        sponge.absorb(deep[1]);
        let mut blinders = [bfe!(0); 10];
        for j in 0..COPIES {
            blinders[3 * j..3 * j + 3].copy_from_slice(&x[j][NUM_CIRCUIT_INPUTS - 1].coefficients);
        }
        sponge.absorb(blinders);
        let absorb_root = |sponge: &mut Tip5, root: Digest| {
            let mut words = [bfe!(0); 10];
            words[..5].copy_from_slice(&root.values());
            sponge.absorb(words);
            sponge.squeeze()
        };
        let xfe = |w: &[BFieldElement]| XFieldElement::new([w[0], w[1], w[2]]);
        let squeezed = absorb_root(&mut sponge, root_w);
        let (beta, gamma, r) = (
            xfe(&squeezed[0..]),
            xfe(&squeezed[3..]),
            xfe(&squeezed[6..]),
        );
        let zeta = xfe(&absorb_root(&mut sponge, root_z));

        let horner = |xs: &[XFieldElement]| xs.iter().rev().fold(xfe!(0), |acc, &c| acc * r + c);
        let rho = r.mod_pow_u32(num_inputs as u32);
        let v = horner(&x[0]) + rho * horner(&x[1]);

        let n = snippet.n();
        let omega = snippet.omega();
        let zh = zeta.mod_pow_u32(n as u32) - xfe!(1);
        let l0 = zh / ((zeta - xfe!(1)) * bfe!(n));
        let ln = zh / ((zeta - omega.inverse()) * bfe!(n) * omega);

        let mut values: Vec<XFieldElement> = (0..val::COUNT).map(|_| rng.random()).collect();
        let vl = |t: usize| values[t];
        let gate = |j: usize| {
            let [a, b, c] = [0, 1, 2].map(|w| vl(val::wire(j, w)));
            vl(val::Q_M) * a * b
                + vl(val::Q_L) * a
                + vl(val::Q_R) * b
                + vl(val::Q_O) * c
                + vl(val::Q_C)
        };
        let c_g = gate(0) + r * gate(1);
        let c_z0 = l0 * (vl(val::Z) - xfe!(1));
        let c_s0 = l0 * vl(val::S);
        let c_s2 = ln * (vl(val::S) - v);
        let rows = (0..COPIES)
            .map(|j| {
                let [a, b, c] = [0, 1, 2].map(|w| vl(val::wire(j, w)));
                rho.mod_pow_u32(j as u32) * (r * r * a + r * b + c)
            })
            .sum::<XFieldElement>();
        let c_s1 = (vl(val::S_NEXT)
            - vl(val::S)
            - vl(val::Q_IN) * ((r * r * r - xfe!(1)) * vl(val::S) + rows))
            * (zeta - omega.inverse());
        let g = bfe!(COSET_GENERATOR);
        let (mut sigma_side, mut id_side) = (vl(val::Z_NEXT), vl(val::Z));
        for j in 0..COPIES {
            for w in 0..3 {
                let wire = vl(val::wire(j, w));
                let delta = g.mod_pow(3 * j as u64);
                sigma_side *= wire + beta * delta * vl(val::sigma(w)) + gamma;
                id_side *= wire + beta * g.mod_pow((w + 3 * j) as u64) * zeta + gamma;
            }
        }
        let c_z1 = sigma_side - id_side;
        for (t, c) in [
            (val::T_G, c_g),
            (val::T_Z0, c_z0),
            (val::T_Z1, c_z1),
            (val::T_S0, c_s0),
            (val::T_S1, c_s1),
            (val::T_S2, c_s2),
        ] {
            values[t] = c / zh;
        }

        let ram = memory(&deep, &x, &values);
        let tokens = [root_w, root_z]
            .iter()
            .flat_map(|d| d.values().into_iter().rev())
            .collect::<Vec<_>>();
        let nd = NonDeterminism::new(tokens).with_ram(ram);
        let obligations = snippet.obligations(root_w, root_z, zeta, &values);
        Instance {
            snippet,
            nd,
            obligations,
        }
    }

    fn program(snippet: &PlonkChecks) -> Program {
        let mut library = Library::new();
        let code = snippet.code(&mut library);
        let program = triton_asm!(
            call {snippet.entrypoint()}
            halt
            {&code}
            {&library.all_imports()}
        );
        let arguments = [RECORDS[0], RECORDS[1], VALUES].map(|w| bfe!(w));
        let stack = [snippet.init_stack_for_isolated_run(), arguments.to_vec()].concat();
        prepend_program_with_stack_setup(&stack, &Program::new(&program))
    }

    fn run(snippet: &PlonkChecks, nd: NonDeterminism) -> Result<Vec<BFieldElement>, String> {
        let mut vm = VMState::new(program(snippet), PublicInput::default(), nd);
        vm.run().map_err(|e| e.to_string())?;
        Ok(vm.obligation_stream)
    }

    #[test]
    fn honest_values_pass_and_give_the_obligations() {
        for seed in 0..2 {
            let instance = instance(seed);
            let stream = run(&instance.snippet, instance.nd).unwrap();
            assert_eq!(Obligation::stream(&instance.obligations), stream);
        }
    }

    #[test]
    fn a_wrong_value_fails() {
        let instance = instance(1);
        for t in 0..val::COUNT {
            if (val::Z_NEXT + 2..val::P).contains(&t) {
                continue; // values of Z at ζω that no check reads
            }
            let mut nd = instance.nd.clone();
            let address = bfe!(VALUES + 3 * t as u64 + 1);
            *nd.ram.get_mut(&address).unwrap() += bfe!(1);
            let err = run(&instance.snippet, nd).unwrap_err();
            assert!(err.contains(&ERROR_ID.to_string()), "value {t}: {err}");
        }
    }

    #[test]
    fn a_wrong_input_fails() {
        let instance = instance(2);
        // the first and last input of each of the five regions of each copy
        let starts = [
            0,
            NUM_MAIN,
            NUM_MAIN + NUM_AUX,
            2 * NUM_MAIN + NUM_AUX,
            2 * NUM_MAIN + 2 * NUM_AUX,
            NUM_CIRCUIT_INPUTS,
        ];
        let inputs = starts
            .windows(2)
            .flat_map(|w| [w[0], w[1] - 1])
            .collect::<Vec<_>>();
        for (copy, t) in (0..COPIES).flat_map(|j| inputs.iter().map(move |&t| (j, t))) {
            let mut nd = instance.nd.clone();
            let address = bfe!(input_address(copy, t) + 2);
            *nd.ram.get_mut(&address).unwrap() += bfe!(1);
            let err = run(&instance.snippet, nd).unwrap_err();
            assert!(
                err.contains(&ERROR_ID.to_string()),
                "copy {copy}, input {t}: {err}"
            );
        }
    }

    #[ignore = "prints a profile"]
    #[test]
    fn profile_plonk_checks() {
        let instance = instance(3);
        let profile = crate::generate_full_profile(
            "plonk_checks",
            program(&instance.snippet),
            &PublicInput::default(),
            &instance.nd,
        );
        println!("{profile}");
    }

    /// The proof of the prover for the AIR relations of two proofs of
    /// different programs passes, and the snippet writes the obligations of
    /// the prover's witnesses.
    #[test]
    fn a_proof_of_the_prover_passes() {
        use super::super::air_inputs::AirInputs;
        use super::super::prover;

        let stark = Stark::default();
        let inputs = [
            triton_program!(read_io 1 push 2 mul write_io 1 halt),
            triton_program!(read_io 1 push 3 add write_io 1 halt),
        ]
        .map(|program| {
            let input = PublicInput::new(bfe_vec![21]);
            let (_, claim, proof) =
                triton_vm::prove_program(program, input, NonDeterminism::default()).unwrap();
            AirInputs::of(&stark, &claim, &proof).unwrap()
        });

        let circuit = prover::Circuit::new(14);
        let mut snippet = PlonkChecks {
            log2_n: 14,
            log2_domain_length: 17,
            domain_offset: bfe!(7),
            degree_bound_dy: 1 << 17,
            root_p: Digest::default(),
        };
        snippet.root_p = prover::fixed_root(&snippet, &circuit);
        let proof = prover::prove(&snippet, &circuit, [&inputs[0], &inputs[1]], [0; 32]);

        let deep = inputs.each_ref().map(|i| i.binding_words());
        let x = [0, 1].map(|j| [inputs[j].inputs(), vec![proof.blinders[j]]].concat());
        let nd = NonDeterminism::new(proof.tokens()).with_ram(memory(&deep, &x, &proof.values));
        let stream = run(&snippet, nd).unwrap();
        let obligations = proof
            .witnesses
            .iter()
            .map(|w| {
                let m = w.points.len() as u32;
                w.obligation(snippet.degree_bound_dy + m).unwrap()
            })
            .collect::<Vec<_>>();
        assert_eq!(Obligation::stream(&obligations), stream);

        // a proof for a changed input fails
        let mut changed = inputs[1].clone();
        changed.quotient_value += bfe!(1);
        let proof = prover::prove(&snippet, &circuit, [&inputs[0], &changed], [0; 32]);
        let x = [
            [inputs[0].inputs(), vec![proof.blinders[0]]].concat(),
            [changed.inputs(), vec![proof.blinders[1]]].concat(),
        ];
        let nd = NonDeterminism::new(proof.tokens()).with_ram(memory(&deep, &x, &proof.values));
        let err = run(&snippet, nd).unwrap_err();
        assert!(err.contains(&ERROR_ID.to_string()), "{err}");
    }
}
