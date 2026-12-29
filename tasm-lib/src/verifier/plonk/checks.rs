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

/// The number of columns of `P` per copy: `q_M, q_L, q_R, q_O, q_C, σ_a,
/// σ_b, σ_c`.
pub const P_COPY_WIDTH: usize = 8;

/// The width of `P`: the columns of each copy, then `q_in`, which the copies
/// share. If the keys of the two inner proofs are equal, so are the circuits
/// of the copies, and `P` has the columns of copy 0 and `q_in` alone,
/// [`P_WIDTH_EQUAL`] of them; the values of copy 1 are then those of copy 0.
pub const P_WIDTH: usize = COPIES * P_COPY_WIDTH + 1;

/// The width of `P` if the keys of the two inner proofs are equal.
pub const P_WIDTH_EQUAL: usize = P_COPY_WIDTH + 1;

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
    /// Selector `k` of copy `j`: `q_M, q_L, q_R, q_O, q_C` for `k = 0..5`.
    pub const fn q(j: usize, k: usize) -> usize {
        P + super::P_COPY_WIDTH * j + k
    }
    pub const fn sigma(j: usize, w: usize) -> usize {
        q(j, 5 + w)
    }
    pub const Q_IN: usize = P + super::COPIES * super::P_COPY_WIDTH;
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
    /// The Horner value of the input of copy 1.
    pub const V1: usize = 21;
    /// The root of `P` for the keys of the inner proofs, and 1 once found;
    /// the word after the found flag is 1 if the keys are equal.
    pub const ROOT_P: usize = 22;
    pub const FOUND: usize = 24;
    pub const COUNT: usize = 25;
}

const ERROR_ID: usize = 720;

/// The PLONK checks of V₂ for one proof of the AIR relations and the deferred
/// checks of its two inner proofs.
///
/// ```text
/// BEFORE: _ *record0 *record1 *values
/// AFTER:  _
/// ```
///
/// `*record_i` is the [record] of inner proof
/// `i`, and `*values` points to the [`val::COUNT`] values of the
/// obligations, extension-field elements. Copy `i` of the circuit has the
/// input of the AIR relation of inner proof `i`, the blinder of the record,
/// and the cells of the regions of the record, padded with zeros to
/// `3·num_input_rows` elements. The circuit of copy `i` depends on the key
/// of inner proof `i`; `roots` holds the root of `P` for each supported pair
/// of keys, and other pairs fail.
/// The roots of `W` and `Z` come from the secret input, each as 5
/// individual tokens in reverse.
#[derive(Debug, Clone, Eq, PartialEq, Hash)]
pub struct PlonkChecks {
    pub log2_n: u32,
    /// The number of input rows of both circuits.
    pub num_input_rows: usize,
    pub log2_domain_length: u32,
    pub domain_offset: BFieldElement,
    /// The degree bound `d_y` of the batched DEEP word.
    pub degree_bound_dy: u32,
    /// The root of `P` for each [pair code](pair_code) of supported keys.
    pub roots: Vec<(u64, Digest)>,
}

/// The code of the keys of the two inner proofs, from their
/// [codes](super::air_inputs::key_code).
pub fn pair_code(codes: [u64; COPIES]) -> u64 {
    (codes[0] << 16) + codes[1]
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

    /// The obligations, for given roots, point and values; `equal` if the
    /// keys of the two inner proofs are.
    pub fn obligations(
        &self,
        equal: bool,
        root_w: Digest,
        root_z: Digest,
        root_p: Digest,
        zeta: XFieldElement,
        values: &[XFieldElement],
    ) -> Vec<Obligation> {
        let obligation =
            |root, width: usize, points: Vec<XFieldElement>, values: &[_]| Obligation {
                root,
                domain_offset: self.domain_offset,
                log2_domain_length: self.log2_domain_length,
                degree_bound: self.degree_bound_dy - 2 + points.len() as u32,
                width: width as u32,
                points,
                values: values.to_vec(),
            };
        let zeta_next = zeta * self.omega();
        let mut obligations = vec![
            obligation(root_w, W_WIDTH, vec![zeta], &values[..val::Z]),
            obligation(
                root_z,
                Z_WIDTH,
                vec![zeta, zeta_next],
                &values[val::Z..val::P],
            ),
            obligation(root_p, P_WIDTH, vec![zeta], &values[val::P..]),
        ];
        if equal {
            let p = [&values[val::P..val::q(1, 0)], &values[val::Q_IN..]].concat();
            obligations[2] = obligation(root_p, P_WIDTH_EQUAL, vec![zeta], &p);
        }
        obligations
    }

    /// The source of every word of the obligation stream, found by encoding
    /// obligations whose variable words are distinct markers.
    fn stream_sources(&self, equal: bool) -> Vec<Source> {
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
        let root_p = Digest::new(words(3 * slot::ROOT_P, 5).try_into().unwrap());
        let zeta = XFieldElement::new(words(3 * slot::ZETA, 3).try_into().unwrap());
        let zeta_next = XFieldElement::new(words(3 * slot::ZETA_NEXT, 3).try_into().unwrap());
        let values = (0..val::COUNT)
            .map(|t| XFieldElement::new(std::array::from_fn(|i| mark(Source::Value(3 * t + i)))))
            .collect::<Vec<_>>();
        let mut obligations = self.obligations(equal, root_w, root_z, root_p, zeta, &values);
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
        let pow = library.import(Box::new(crate::arithmetic::xfe::mod_pow_u32::XfeModPowU32));
        // the descriptor at hand and the first descriptor, and the fields of
        // the region at hand
        let words = library.kmalloc(10).write_address();
        let word = |i: u64| words + bfe!(i);
        let [
            cur,
            end,
            kind,
            deficit,
            filled,
            ptr,
            num_steps,
            end1,
            end4,
            end16,
        ] = std::array::from_fn(|i| word(i as u64));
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

        // Challenges. The binding words of the records bind the input.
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

        // v = Σ_t x0[t] r^t + r^(3m) Σ_t x1[t] r^t by Horner's rule, over the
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
        // the root of P for the pair of keys
        let entrypoint = self.entrypoint();
        let root_label = |i: usize| format!("{entrypoint}_root_{i}");
        let lookup = self
            .roots
            .iter()
            .enumerate()
            .map(|(i, (code, _))| format!("dup 0 push {code} eq skiz call {}\n", root_label(i)))
            .collect::<String>();
        let root_p = s(slot::ROOT_P);
        let found = s(slot::FOUND);
        let roots = self
            .roots
            .iter()
            .enumerate()
            .map(|(i, (code, root))| {
                let words = root.values().iter().rev().map(|w| format!("push {w} ")).collect::<String>();
                let equal = u64::from(code >> 16 == code & 0xffff);
                format!(
                    "{}: {words} push {root_p} write_mem 5 pop 1 push {equal} push 1 push {found} write_mem 2 pop 1 return\n",
                    root_label(i)
                )
            })
            .collect::<String>();
        let key = record::KEY;
        let select_root = format!(
            "// _ *record0 *record1 *values
             push 0 push {found} write_mem 1 pop 1
             dup 2 addi {key} read_mem 1 pop 1 push {} mul
             dup 2 addi {key} read_mem 1 pop 1 add
             {lookup}
             pop 1
             push {found} read_mem 1 pop 1 assert error_id {}",
            1 << 16,
            ERROR_ID + 1,
        );

        // The Horner value of the regions of a record, from the last cell of
        // the last region: a region's cells beyond those filled are zero, by
        // a power of r.
        // _ *rec g g g [r³] [r²] [r] [acc] → the same, with acc updated
        let r_word = s(slot::R) + bfe!(2);
        let regions_label = format!("{entrypoint}_regions");
        let region_kinds = [("word", 1, "read_mem 1 pop 1 add", 3, "b_horner3"), ("xfe", 3, "read_mem 3 pop 1 xx_add", 9, "x_horner3")]
            .map(|(name, size, add_cell, step, horner)| {
                let l = |x: &str| format!("{entrypoint}_{name}_{x}");
                format!(
                    "{region}:
                       push {ptr} read_mem 1 pop 1 push {filled} read_mem 1 pop 1 push {size} mul add addi -1
                       push 3 push {filled} read_mem 1 pop 1 div_mod
                       // _ [acc] *last q r
                       swap 1 push {num_steps} write_mem 1 pop 1
                       call {head}
                       pop 1
                       // _ g g g [r³] [r²] [r] [acc] *p: single steps to end1, four
                       // at a time to end4, then 16 at a time to end16. The
                       // instruction overwrites the g's.
                       push 16 push {num_steps} read_mem 1 pop 1 div_mod
                       push 4 swap 1 div_mod
                       push -{step} mul dup 3 add push {end1} write_mem 1 pop 1
                       push -{step4} mul push {end1} read_mem 1 pop 1 add push {end4} write_mem 1 pop 1
                       push -{step16} mul push {end4} read_mem 1 pop 1 add push {end16} write_mem 1 pop 1
                       call {body1}
                       call {body4}
                       call {body16}
                       pop 1
                       return
                     {head}:
                       dup 0 push 0 eq skiz return
                       pick 4 pick 4 pick 4 push {r_word} read_mem 3 pop 1 xx_mul
                       dup 4 {add_cell}
                       pick 4 addi -{size} pick 4 addi -1
                       recurse
                     {body1}:
                       dup 0 push {end1} read_mem 1 pop 1 eq skiz return
                       {horner}
                       recurse
                     {body4}:
                       dup 0 push {end4} read_mem 1 pop 1 eq skiz return
                       {horner4}
                       recurse
                     {body16}:
                       dup 0 push {end16} read_mem 1 pop 1 eq skiz return
                       {horner16}
                       recurse
                    ",
                    region = l("region"),
                    head = l("head"),
                    body1 = l("body1"),
                    body4 = l("body4"),
                    body16 = l("body16"),
                    step4 = 4 * step,
                    step16 = 16 * step,
                    horner4 = format!("{horner} ").repeat(4),
                    horner16 = format!("{horner} ").repeat(16),
                )
            })
            .join("\n");
        let regions_code = format!(
            "{regions_label}:
               dup 15 addi {first} push {end} write_mem 1 pop 1
               dup 15 addi {num} read_mem 1 pop 1 push {d} mul push {end} read_mem 1 pop 1 add
               push {cur} write_mem 1 pop 1
               call {regions_label}_loop
               return
             {regions_label}_loop:
               push {cur} read_mem 1 pop 1 push {end} read_mem 1 pop 1 eq skiz return
               push {cur} read_mem 1 pop 1 addi 3 read_mem 4 pop 1
               // _ [acc] ptr filled cells kind
               push {kind} write_mem 1 pop 1
               dup 1 push -1 mul add push {deficit} write_mem 1 pop 1
               push {filled} write_mem 1 pop 1
               push {ptr} write_mem 1 pop 1
               push {deficit} read_mem 1 pop 1 push 0 eq push 0 eq skiz call {regions_label}_skip
               push {kind} read_mem 1 pop 1 skiz call {entrypoint}_xfe_region
               push {kind} read_mem 1 pop 1 push 0 eq skiz call {entrypoint}_word_region
               push {cur} read_mem 1 pop 1 addi -{d} push {cur} write_mem 1 pop 1
               recurse
             {regions_label}_skip:
               push {deficit} read_mem 1 pop 1 push {r_word} read_mem 3 pop 1 call {pow} xx_mul
               return
             {region_kinds}
            ",
            first = record::REGIONS as i64 - record::DESCRIPTOR as i64,
            num = record::NUM_REGIONS,
            d = record::DESCRIPTOR,
        );

        let horner = format!(
            "pick 2 pick 2
             push {ws} {alpha_powers}
             // _ *values *record0 *record1 *ws
             addi 11 read_mem 5 read_mem 5 read_mem 2 pop 1
             push 0 push 0 push 0
             // _ *values *record0 *record1 g g g [r³] [r²] [r] [acc]
             call {regions_label}
             {copy}
             push {v1} write_mem 3 pop 1 push 0 push 0 push 0
             pick 15 pop 1
             call {regions_label}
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
            v1 = s(slot::V1),
        );
        // equal keys: the values of P of copy 1 are those of copy 0
        let equal = found + bfe!(1);
        let copy_p_label = format!("{entrypoint}_copy_p");
        let copy_p = (0..P_COPY_WIDTH)
            .map(|k| {
                let (from, to) = (3 * val::q(0, k) + 2, 3 * val::q(1, k));
                format!("dup 0 addi {from} read_mem 3 pop 1 dup 3 addi {to} write_mem 3 pop 1\n")
            })
            .collect::<String>();
        let copy_p = format!("{copy_p_label}: {copy_p} return\n");
        b.code = select_root
            + "\n"
            + &transcript
            + "\n"
            + &horner
            + &format!("\npush {equal} read_mem 1 pop 1 skiz call {copy_p_label}\n");

        // v = V_0 + ρ V_1, ρ = r^(3m)
        b.pow(slot::R, 3 * self.num_input_rows as u64);
        b.st(slot::RHO);
        b.ld(slot::V1);
        b.ld(slot::RHO);
        b.mul();
        b.ld(slot::V);
        b.add();
        b.st(slot::V);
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
            b.ldv(val::q(j, 0));
            b.ldv(a);
            b.mul();
            b.ldv(bb);
            b.mul();
            for (q, w) in [(val::q(j, 1), a), (val::q(j, 2), bb), (val::q(j, 3), c)] {
                b.ldv(q);
                b.ldv(w);
                b.mul();
                b.add();
            }
            b.ldv(val::q(j, 4));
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
                b.ldv(val::sigma(j, w));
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

        // the obligations, for keys that differ and for equal keys
        let follows = |a: Source, c: Source, t: usize| match (a, c) {
            (Source::Constant(_), Source::Constant(_)) => true,
            (Source::Static(a), Source::Static(c)) | (Source::Value(a), Source::Value(c)) => {
                c == a + t
            }
            _ => false,
        };
        let stream = |sources: Vec<Source>| {
            let mut code_out = String::new();
            let mut i = 0;
            while i < sources.len() {
                let run = (0..5)
                    .take_while(|&t| {
                        i + t < sources.len() && follows(sources[i], sources[i + t], t)
                    })
                    .count();
                let code = match sources[i] {
                    Source::Constant(_) => (i..i + run)
                        .rev()
                        .map(|t| match sources[t] {
                            Source::Constant(c) => format!("push {} ", c.value()),
                            _ => unreachable!(),
                        })
                        .collect::<String>(),
                    Source::Static(a) => {
                        format!("push {} read_mem {run} pop 1", b.addr(a + run - 1))
                    }
                    // `*values` is on top while the obligations are written
                    Source::Value(a) => format!("dup 0 addi {} read_mem {run} pop 1", a + run - 1),
                };
                code_out.push_str(&format!("{code} write_pcs {run}\n"));
                i += run;
            }
            code_out
        };
        let stream_differ = stream(self.stream_sources(false));
        let stream_equal_label = format!("{entrypoint}_stream_equal");
        let stream_differ_label = format!("{entrypoint}_stream_differ");
        let stream_equal = stream(self.stream_sources(true));
        b.emit(
            &format!(
                "push {equal} read_mem 1 pop 1 push 1 swap 1
                 skiz call {entrypoint}_stream_equal
                 skiz call {entrypoint}_stream_differ"
            ),
            0,
        );

        let code = b.code;
        triton_asm!(
            {entrypoint}:
                {code}
                pop 1
                return
            {stream_equal_label}:
                pop 1
                {stream_equal}
                push 0
                return
            {stream_differ_label}:
                {stream_differ}
                return
            {copy_p}
            {roots}
            {regions_code}
        )
    }
}

#[cfg(test)]
mod tests {
    use rand::prelude::*;
    use twenty_first::math::traits::ModPowU32;
    use twenty_first::prelude::Sponge;
    use twenty_first::prelude::Tip5;

    use super::super::air_inputs::NUM_CIRCUIT_INPUTS;
    use super::*;
    use crate::test_helpers::prepend_program_with_stack_setup;

    const RECORDS: [u64; 2] = [100_000, 200_000];
    const ROWS: u64 = 300_000;
    const VALUES: u64 = 50_000;
    const CELLS: u64 = 600_000;

    /// The regions of each copy, as (kind, cells, filled): 0 for words, 1 for
    /// extension-field elements.
    const REGIONS: [&[(u64, usize, usize)]; COPIES] = [
        &[(0, 7, 5), (1, 10, 10), (0, 9, 9), (1, 4, 1)],
        &[(1, 5, 2), (0, 3, 3), (0, 1, 0), (1, 8, 8)],
    ];

    /// The address of the first cell of region `i` of copy `j`.
    fn cell_address(j: usize, i: usize) -> u64 {
        CELLS + 100_000 * (64 * j + i) as u64
    }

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
    /// of the values. The inputs beyond [`NUM_CIRCUIT_INPUTS`] are the cells
    /// of [`REGIONS`] if `with_regions`; memory holds garbage after the
    /// filled cells of each region.
    fn memory(
        deep: &[[BFieldElement; 10]],
        x: &[Vec<XFieldElement>],
        values: &[XFieldElement],
        with_regions: bool,
    ) -> std::collections::HashMap<BFieldElement, BFieldElement> {
        let regions = if with_regions {
            REGIONS.map(<[_]>::to_vec)
        } else {
            [vec![], vec![]]
        };
        memory_of(deep, x, values, &regions, [0, 0])
    }

    /// As [`memory`], with the regions and the key codes of each copy.
    fn memory_of(
        deep: &[[BFieldElement; 10]],
        x: &[Vec<XFieldElement>],
        values: &[XFieldElement],
        regions: &[Vec<(u64, usize, usize)>; COPIES],
        keys: [u64; COPIES],
    ) -> std::collections::HashMap<BFieldElement, BFieldElement> {
        let mut ram = std::collections::HashMap::new();
        for (j, x) in x.iter().enumerate() {
            let (air, mut cells) = x.split_at(NUM_CIRCUIT_INPUTS);
            for (t, x) in air.iter().enumerate() {
                write_xfes(&mut ram, input_address(j, t), &[*x]);
            }
            ram.insert(bfe!(RECORDS[j] + record::KEY as u64), bfe!(keys[j]));
            let regions = &regions[j];
            ram.insert(
                bfe!(RECORDS[j] + record::NUM_REGIONS as u64),
                bfe!(regions.len() as u64),
            );
            for (i, &(kind, num_cells, filled)) in regions.iter().enumerate() {
                let at = cell_address(j, i);
                let descriptor = RECORDS[j] + (record::REGIONS + record::DESCRIPTOR * i) as u64;
                for (k, w) in [kind, num_cells as u64, filled as u64, at]
                    .into_iter()
                    .enumerate()
                {
                    ram.insert(bfe!(descriptor + k as u64), bfe!(w));
                }
                for (c, x) in cells[..num_cells].iter().enumerate() {
                    let garbage = bfe!(1_000 + c as u64);
                    match kind {
                        0 => {
                            let word = if c < filled {
                                x.coefficients[0]
                            } else {
                                garbage
                            };
                            ram.insert(bfe!(at + c as u64), word);
                        }
                        _ => {
                            let x = if c < filled { *x } else { garbage.lift() };
                            write_xfes(&mut ram, at + 3 * c as u64, &[x]);
                        }
                    }
                }
                cells = &cells[num_cells..];
            }
        }
        for (j, d) in deep.iter().enumerate() {
            for (t, &w) in d.iter().enumerate() {
                ram.insert(bfe!(RECORDS[j] + (record::BINDING + t) as u64), w);
            }
            for k in 0..4 {
                ram.insert(bfe!(RECORDS[j] + k as u64), bfe!(row_address(j, k)));
            }
        }
        write_xfes(&mut ram, VALUES, values);
        ram
    }

    /// An instance whose values satisfy the six checks.
    fn instance(seed: u64) -> Instance {
        let mut rng = StdRng::seed_from_u64(seed);
        let num_cells = REGIONS.map(|r| r.iter().map(|&(_, c, _)| c).sum::<usize>());
        let max_inputs = NUM_CIRCUIT_INPUTS + num_cells.iter().max().unwrap();
        let root_p = rng.random();
        let snippet = PlonkChecks {
            log2_n: 14,
            num_input_rows: max_inputs.div_ceil(3) + 1,
            log2_domain_length: 22,
            domain_offset: bfe!(7),
            degree_bound_dy: 1 << 20,
            roots: vec![(17, rng.random()), (0, root_p), (5, rng.random())],
        };
        let deep: [[BFieldElement; 10]; 2] = rng.random();
        // the cells beyond those filled are zero, and word cells lie in 𝔽
        let x: [Vec<XFieldElement>; 2] = std::array::from_fn(|j| {
            let air = (0..NUM_CIRCUIT_INPUTS)
                .map(|_| rng.random())
                .collect::<Vec<_>>();
            let cells = REGIONS[j].iter().flat_map(|&(kind, num_cells, filled)| {
                (0..num_cells)
                    .map(|c| match (c < filled, kind) {
                        (false, _) => xfe!(0),
                        (true, 0) => rng.random::<BFieldElement>().lift(),
                        (true, _) => rng.random(),
                    })
                    .collect::<Vec<_>>()
            });
            air.into_iter().chain(cells.collect::<Vec<_>>()).collect()
        });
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
        let rho = r.mod_pow_u32(3 * snippet.num_input_rows as u32);
        let v = horner(&x[0]) + rho * horner(&x[1]);

        let n = snippet.n();
        let omega = snippet.omega();
        let zh = zeta.mod_pow_u32(n as u32) - xfe!(1);
        let l0 = zh / ((zeta - xfe!(1)) * bfe!(n));
        let ln = zh / ((zeta - omega.inverse()) * bfe!(n) * omega);

        // pair code 0: equal keys, so copy 1 has the values of P of copy 0
        let mut values: Vec<XFieldElement> = (0..val::COUNT).map(|_| rng.random()).collect();
        for k in 0..P_COPY_WIDTH {
            values[val::q(1, k)] = values[val::q(0, k)];
        }
        let vl = |t: usize| values[t];
        let gate = |j: usize| {
            let [a, b, c] = [0, 1, 2].map(|w| vl(val::wire(j, w)));
            vl(val::q(j, 0)) * a * b
                + vl(val::q(j, 1)) * a
                + vl(val::q(j, 2)) * b
                + vl(val::q(j, 3)) * c
                + vl(val::q(j, 4))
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
                sigma_side *= wire + beta * delta * vl(val::sigma(j, w)) + gamma;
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

        let ram = memory(&deep, &x, &values, true);
        let tokens = [root_w, root_z]
            .iter()
            .flat_map(|d| d.values().into_iter().rev())
            .collect::<Vec<_>>();
        let nd = NonDeterminism::new(tokens).with_ram(ram);
        let obligations = snippet.obligations(true, root_w, root_z, root_p, zeta, &values);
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
            if (val::q(1, 0)..val::Q_IN).contains(&t) {
                continue; // values of P of copy 1, which copy 0 overwrites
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
        // and the first and last filled cell of each region
        let cells = |j: usize| {
            REGIONS[j]
                .iter()
                .enumerate()
                .filter(|&(_, &(_, _, filled))| filled > 0)
                .flat_map(move |(i, &(kind, _, filled))| {
                    let size = 1 + 2 * kind;
                    [0, filled - 1].map(|c| cell_address(j, i) + size * c as u64 + size - 1)
                })
                .collect::<Vec<_>>()
        };
        let addresses = (0..COPIES).flat_map(|j| {
            inputs
                .iter()
                .map(move |&t| (j, input_address(j, t) + 2))
                .chain(cells(j).into_iter().map(move |a| (j, a)))
        });
        for (copy, address) in addresses {
            let t = address;
            let mut nd = instance.nd.clone();
            let address = bfe!(address);
            *nd.ram.get_mut(&address).unwrap() += bfe!(1);
            let err = run(&instance.snippet, nd).unwrap_err();
            assert!(
                err.contains(&ERROR_ID.to_string()),
                "copy {copy}, address {t}: {err}"
            );
        }
    }

    #[test]
    fn an_unsupported_pair_of_keys_fails() {
        let instance = instance(0);
        let mut nd = instance.nd.clone();
        nd.ram
            .insert(bfe!(RECORDS[1] + record::KEY as u64), bfe!(1));
        let err = run(&instance.snippet, nd).unwrap_err();
        assert!(err.contains(&(ERROR_ID + 1).to_string()), "{err}");
    }

    /// A proof of the prover for the records that the verifier that defers
    /// the AIR writes for two proofs of different keys passes.
    #[test]
    fn a_proof_for_the_deferred_checks_of_two_proofs_passes() {
        use super::super::air_inputs::key_code;
        use super::super::deferred::Shape;
        use super::super::deferred::read_cells;
        use super::super::prover;
        use crate::verifier::stark_verify::tests::DEFERRING_RECORD;
        use crate::verifier::stark_verify::tests::proof_with_direct_obligations;
        use crate::verifier::stark_verify::tests::run_deferring_verifier;

        let stark = Stark::default();
        let program = triton_program!(read_io 1 push 2 mul write_io 1 halt);
        let (_, claim, proof) = triton_vm::prove_program(
            program,
            PublicInput::new(bfe_vec![21]),
            NonDeterminism::default(),
        )
        .unwrap();
        let pairs = [(claim, proof), proof_with_direct_obligations(stark, 2)];
        let record = bfe!(DEFERRING_RECORD);
        let copies = pairs.each_ref().map(|(claim, proof)| {
            let (air, ram) = run_deferring_verifier(stark, claim, proof).unwrap();
            let word = |a: BFieldElement| ram.get(&a).copied().unwrap_or_default();
            let (key, cells) = read_cells(&stark, word, record);
            let at = |offset: usize| word(record + bfe!(offset as u64));
            let regions = (0..at(record::NUM_REGIONS).value() as usize)
                .map(|i| {
                    let d = |k: usize| at(record::REGIONS + record::DESCRIPTOR * i + k).value();
                    (d(0), d(1) as usize, d(2) as usize)
                })
                .collect::<Vec<_>>();
            let binding = std::array::from_fn(|i| at(record::BINDING + i));
            let air = air[..NUM_CIRCUIT_INPUTS - 1].to_vec();
            (
                key,
                regions,
                prover::CopyInput {
                    air,
                    cells,
                    binding,
                },
            )
        });
        let shapes = copies.each_ref().map(|(key, ..)| Shape::new(&stark, *key));
        let m = shapes
            .iter()
            .map(|s| NUM_CIRCUIT_INPUTS + s.num_cells())
            .max()
            .unwrap();
        let m = m.div_ceil(3);
        let circuits = shapes
            .each_ref()
            .map(|s| prover::Circuit::with_shape(16, m, s));
        let codes = copies.each_ref().map(|(key, ..)| key_code(key));
        let mut snippet = PlonkChecks {
            log2_n: 16,
            num_input_rows: m,
            log2_domain_length: 19,
            domain_offset: bfe!(7),
            degree_bound_dy: 1 << 18,
            roots: vec![],
        };
        let root = prover::fixed_root(&snippet, [&circuits[0], &circuits[1]]);
        snippet.roots = vec![(pair_code(codes), root)];
        let proof = prover::prove(
            &snippet,
            [&circuits[0], &circuits[1]],
            [&copies[0].2, &copies[1].2],
            [0; 32],
        );

        let deep = copies.each_ref().map(|c| c.2.binding);
        let x = [0, 1].map(|j| {
            let c = &copies[j].2;
            [c.air.clone(), vec![proof.blinders[j]], c.cells.clone()].concat()
        });
        let regions = copies.each_ref().map(|c| c.1.clone());
        let ram = memory_of(&deep, &x, &proof.values, &regions, codes);
        let stream = run(&snippet, NonDeterminism::new(proof.tokens()).with_ram(ram)).unwrap();
        let obligations = proof
            .witnesses
            .iter()
            .map(|w| {
                w.obligation(snippet.degree_bound_dy - 2 + w.points.len() as u32)
                    .unwrap()
            })
            .collect::<Vec<_>>();
        assert_eq!(Obligation::stream(&obligations), stream);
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
            num_input_rows: circuit.num_input_rows,
            log2_domain_length: 17,
            domain_offset: bfe!(7),
            degree_bound_dy: 1 << 17,
            roots: vec![],
        };
        snippet.roots = vec![(0, prover::fixed_root(&snippet, [&circuit, &circuit]))];
        let copies = inputs.each_ref().map(prover::CopyInput::of_air);
        let proof = prover::prove(
            &snippet,
            [&circuit, &circuit],
            [&copies[0], &copies[1]],
            [0; 32],
        );

        let deep = inputs.each_ref().map(|i| i.binding_words());
        let x = [0, 1].map(|j| [inputs[j].inputs(), vec![proof.blinders[j]]].concat());
        let nd =
            NonDeterminism::new(proof.tokens()).with_ram(memory(&deep, &x, &proof.values, false));
        let stream = run(&snippet, nd).unwrap();
        let obligations = proof
            .witnesses
            .iter()
            .map(|w| {
                w.obligation(snippet.degree_bound_dy - 2 + w.points.len() as u32)
                    .unwrap()
            })
            .collect::<Vec<_>>();
        assert_eq!(Obligation::stream(&obligations), stream);

        // a proof for a changed input fails
        let mut changed = inputs[1].clone();
        changed.quotient_value += bfe!(1);
        let changed_copy = prover::CopyInput::of_air(&changed);
        let proof = prover::prove(
            &snippet,
            [&circuit, &circuit],
            [&copies[0], &changed_copy],
            [0; 32],
        );
        let x = [
            [inputs[0].inputs(), vec![proof.blinders[0]]].concat(),
            [changed.inputs(), vec![proof.blinders[1]]].concat(),
        ];
        let nd =
            NonDeterminism::new(proof.tokens()).with_ram(memory(&deep, &x, &proof.values, false));
        let err = run(&snippet, nd).unwrap_err();
        assert!(err.contains(&ERROR_ID.to_string()), "{err}");
    }
}
