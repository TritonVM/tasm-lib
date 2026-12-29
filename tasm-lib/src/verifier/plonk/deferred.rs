//! The checks that a [`StarkVerify`](crate::verifier::stark_verify::StarkVerify)
//! deferring the AIR also defers to the PLONK circuit: the arithmetic of the
//! STIR leaves, after the challenge γ of
//! [`StirVerify`](crate::verifier::stir::StirVerify), and the DEEP check of
//! every first-round query, with the term of the claim's obligations.
//!
//! The verifier leaves the inputs of these checks in *regions* of memory, and
//! lists the regions in its record. The *cells* of a region are its words,
//! for a region of words, or its extension-field elements, for a region of
//! extension-field elements; a cell of a word `w` holds `w` in the base field.
//! A region has a fixed number of cells, given by the [`Shape`] of the inner
//! proof, of which the verifier fills a prefix; the cells beyond it are 0.
//!
//! The cells of the regions follow the input of the AIR relation and the
//! blinder, region by region, in the order of [`Shape::regions`].

use triton_vm::prelude::*;
use triton_vm::stark::Stark;
use twenty_first::math::traits::PrimitiveRootOfUnity;

use super::prover::Affine;
use super::prover::Builder;
use crate::verifier::stir::stir_for;

/// The kind of the cells of a region.
#[derive(Debug, Copy, Clone, Eq, PartialEq)]
pub enum Kind {
    Word,
    Xfe,
}

/// The term of the claim's obligations in the DEEP check of a query, if all
/// obligations share the factor `G(ψ·x, e)` of the degree correction:
/// `G(ψ·x, e)·Σ_g A_g[q]/(x - p_g)` over the `groups` distinct points `p_g`
/// of the obligations, with `G(t, 1) = 1`, `G(t, 2) = 1 + t` and
/// `G(t, 3) = 1 + t + t²`.
#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub struct Term {
    pub groups: usize,
    pub e: u32,
}

/// What fixes the deferred checks of an inner proof: its padded height and
/// the term of its obligations.
#[derive(Debug, Copy, Clone, Eq, PartialEq, Hash)]
pub struct Key {
    pub log2_padded_height: u32,
    pub term: Option<Term>,
}

/// The parameters of the deferred checks of one inner proof.
#[derive(Debug, Clone, Eq, PartialEq)]
pub struct Shape {
    pub key: Key,

    /// The folding factor k of STIR.
    pub k: usize,

    /// Per full round, the numbers t of in-domain and s of out-of-domain
    /// queries.
    pub rounds: Vec<(usize, usize)>,

    /// The number of in-domain queries of the final round.
    pub final_t: usize,

    /// The number of coefficients of the final polynomial.
    pub final_len: usize,
}

/// One scalar cell of the [`Shape`], by its index in region
/// [`Shape::SCALARS`].
pub mod scalar {
    /// `e = (0, 1, 0)`, the generator of the extension field.
    pub const E: usize = 0;
    /// γ of `StirVerify`.
    pub const GAMMA: usize = 1;
    /// The out-of-domain points ξ and ξ·g of the rows, and the points of the
    /// quotient segments, `ξ^S` and `(ξζ)^S`.
    pub const XI: usize = 2;
    pub const XI_NEXT: usize = 3;
    pub const P: usize = 4;
    pub const R: usize = 5;
    /// The batched out-of-domain rows at ξ and ξ·g.
    pub const B_CURR: usize = 6;
    pub const B_NEXT: usize = 7;
    /// The batched out-of-domain quotient segments at the two points.
    pub const Q_P: usize = 8;
    pub const Q_R: usize = 9;
    /// The DEEP weight of the next row.
    pub const W_NEXT: usize = 10;
    /// The weights of the quotient segments at the two points, four each.
    pub const W_P: usize = 11;
    pub const W_R: usize = 15;
    /// ψ of the term of the obligations, or 0.
    pub const PSI_TERM: usize = 19;
    /// `-p_g` of the groups of the term, then 0.
    pub const MINUS_POINTS: usize = 20;
    pub const MAX_GROUPS: usize = 3;
    /// Then: the folding randomness α of every call; ψ, ψ^(n+1) and
    /// ω^-(n+1) of every full round, with n its number of quotient points.
    pub const FIXED: usize = MINUS_POINTS + MAX_GROUPS;
}

/// The number of words of a record of a revealed leaf, as `StirVerify`
/// writes it when deferring: `x`, `x^k`, `(x/ω)^(n+1)` for the number n of
/// quotient points of the previous round (0 in the first call), 1, 0.
pub const LEAF_RECORD: usize = 5;

/// The number of words per query of the buffer of the DEEP check: the
/// batched opened rows, 3 words, and the point x of the query.
pub const DEEP_ROW: usize = 4;

/// The number of words per query of the revealed values of the first round:
/// the value, then the index.
pub const REVEALED: usize = 4;

/// The number of words of the size indicator and the length of a leaf.
pub const LEAF_HEADER: usize = 2;

/// The number of randomized segments of the quotient, the cells per query of
/// the quotient-segment rows, and the number of weights of each of the two
/// out-of-domain points, which weigh segments 0 to 3 and 1 to 4.
pub const NUM_SEGMENTS: usize = 5;
pub const NUM_SEGMENT_WEIGHTS: usize = 4;

impl Shape {
    /// The index of the region of scalars.
    pub const SCALARS: usize = 0;

    pub fn new(stark: &Stark, key: Key) -> Self {
        let stir = stir_for(stark, key.log2_padded_height);
        Self {
            key,
            k: stir.folding_factor(),
            rounds: stir.round_queries(),
            final_t: stir.final_num_in_domain_queries(),
            final_len: stir.final_degree() + 1,
        }
    }

    /// The number of calls of the query processing: one per full round,
    /// then the final round.
    pub fn num_calls(&self) -> usize {
        self.rounds.len() + 1
    }

    /// The number of in-domain queries of call `c`.
    pub fn t(&self, c: usize) -> usize {
        self.rounds.get(c).map_or(self.final_t, |&(t, _)| t)
    }

    /// The number of first-round queries, and of DEEP checks.
    pub fn t0(&self) -> usize {
        self.t(0)
    }

    fn groups(&self) -> usize {
        self.key.term.map_or(0, |t| t.groups)
    }

    pub fn num_scalars(&self) -> usize {
        scalar::FIXED + self.num_calls() + 3 * self.rounds.len()
    }

    /// The regions, in order: the scalars; per call, its leaves, the records
    /// of its leaves, and, after the first call, the quotient values of its
    /// leaves; per full round, the coefficients of A and M and the
    /// out-of-domain points and answers; the coefficients of the final
    /// polynomial and of H; the DEEP buffer, the quotient-segment rows and
    /// the revealed values of the first round; the array of every group.
    pub fn regions(&self) -> Vec<(Kind, usize)> {
        let k = self.k;
        let mut regions = vec![(Kind::Xfe, self.num_scalars())];
        for c in 0..self.num_calls() {
            let t = self.t(c);
            regions.push((Kind::Word, t * (LEAF_HEADER + 3 * k)));
            regions.push((Kind::Word, t * LEAF_RECORD));
            if c > 0 {
                regions.push((Kind::Xfe, t * k));
            }
        }
        for &(t, s) in &self.rounds {
            regions.push((Kind::Xfe, t + s));
            regions.push((Kind::Xfe, t + s));
            regions.push((Kind::Xfe, 2 * s));
        }
        regions.push((Kind::Xfe, self.final_len));
        regions.push((Kind::Xfe, self.final_len));
        let t0 = self.t0();
        regions.push((Kind::Word, DEEP_ROW * t0));
        regions.push((Kind::Xfe, NUM_SEGMENTS * t0));
        regions.push((Kind::Word, REVEALED * t0));
        for _ in 0..self.groups() {
            regions.push((Kind::Xfe, t0));
        }
        regions
    }

    /// The number of cells of all regions.
    pub fn num_cells(&self) -> usize {
        self.regions().iter().map(|&(_, n)| n).sum()
    }
}

impl Key {
    /// The key of the [code](super::air_inputs::key_code).
    pub fn from_code(code: u64) -> Self {
        let (groups, e) = ((code % 16) / 4, code % 4);
        Self {
            log2_padded_height: (code / 16) as u32,
            term: (e > 0).then_some(Term {
                groups: groups as usize,
                e: e as u32,
            }),
        }
    }
}

/// The key and the cells of the regions of the record at `record`, with
/// `word` the memory. Panics if the regions are not those of the key's
/// shape for `stark`.
pub fn read_cells(
    stark: &Stark,
    word: impl Fn(BFieldElement) -> BFieldElement,
    record: BFieldElement,
) -> (Key, Vec<XFieldElement>) {
    use super::air_inputs::record as r;
    let at = |offset: usize| word(record + bfe!(offset as u64));
    let key = Key::from_code(at(r::KEY).value());
    let shape = Shape::new(stark, key);
    let regions = shape.regions();
    assert_eq!(regions.len() as u64, at(r::NUM_REGIONS).value());
    let mut cells = vec![];
    for (i, &(kind, num_cells)) in regions.iter().enumerate() {
        let descriptor = |j: usize| at(r::REGIONS + r::DESCRIPTOR * i + j);
        let expected_kind = match kind {
            Kind::Word => 0,
            Kind::Xfe => 1,
        };
        assert_eq!(expected_kind, descriptor(0).value(), "kind of region {i}");
        assert_eq!(
            num_cells as u64,
            descriptor(1).value(),
            "cells of region {i}"
        );
        let filled = descriptor(2).value() as usize;
        assert!(filled <= num_cells, "region {i}");
        let first = descriptor(3);
        let a = |w: usize| word(first + bfe!(w as u64));
        for c in 0..filled {
            cells.push(match kind {
                Kind::Word => a(c).lift(),
                Kind::Xfe => XFieldElement::new([a(3 * c), a(3 * c + 1), a(3 * c + 2)]),
            });
        }
        cells.resize(cells.len() + num_cells - filled, xfe!(0));
    }
    (key, cells)
}

/// The variables of the cells of each region, from the input `base` on.
struct Cells(Vec<Vec<Affine>>);

impl Cells {
    fn new(shape: &Shape, base: usize) -> Self {
        let mut next = base;
        let regions = shape
            .regions()
            .iter()
            .map(|&(_, n)| {
                let cells = (next..next + n).map(Affine::var).collect();
                next += n;
                cells
            })
            .collect();
        Self(regions)
    }
}

/// Emit the gates of the deferred checks of `shape`, whose cells start at
/// input `base`.
pub(super) fn gates(b: &mut Builder, shape: &Shape, base: usize) {
    let cells = Cells::new(shape, base);
    let mut regions = cells.0.iter();
    let scalars = regions.next().unwrap().clone();
    let k = shape.k;
    let r = shape.rounds.len();
    let mut calls = vec![];
    for c in 0..shape.num_calls() {
        let leaves = regions.next().unwrap();
        let records = regions.next().unwrap();
        let quotients = if c > 0 { regions.next() } else { None };
        calls.push((leaves, records, quotients));
    }
    let mut rounds = vec![];
    for _ in 0..r {
        let a = regions.next().unwrap();
        let m = regions.next().unwrap();
        let ood = regions.next().unwrap();
        rounds.push((a, m, ood));
    }
    let final_polynomial = regions.next().unwrap();
    let h = regions.next().unwrap();
    let deep_rows = regions.next().unwrap();
    let segments = regions.next().unwrap();
    let revealed = regions.next().unwrap();
    let arrays = regions.collect::<Vec<_>>();

    let e = scalars[scalar::E];
    let e2 = b.mul(e, e);
    // the extension-field element of three words
    let xfe = |b: &mut Builder, w: &[Affine]| {
        let w1 = b.mul(w[1], e);
        let w2 = b.mul(w[2], e2);
        let sum = b.add(w[0], w1);
        b.add(sum, w2)
    };
    let fixed = |i: usize| scalars[scalar::FIXED + i];
    let alpha = |c: usize| fixed(c);
    let round_scalar = |rho: usize, i: usize| fixed(shape.num_calls() + 3 * rho + i);

    // STIR, as the end pass of `StirVerify` checks it.
    let gamma = scalars[scalar::GAMMA];
    let gamma_k1 = b.pow(gamma, k - 1);
    let gamma_k = b.mul(gamma_k1, gamma);
    let ck = gamma_k1.scale(bfe!(k as u64));
    let omega = BFieldElement::primitive_root_of_unity(k as u64).unwrap();
    let inv_k = bfe!(k as u64).inverse();
    let one = Affine::constant(bfe!(1));
    // A, N, -Z and M of the previous round
    let mut previous: Option<(Affine, Affine, Affine, Affine)> = None;
    for (c, &(leaves, records, quotients)) in calls.iter().enumerate() {
        let a_gamma = match rounds.get(c) {
            Some((a, _, _)) => b.horner(a, gamma),
            None => b.horner(final_polynomial, gamma),
        };
        let alpha_c = alpha(c);
        let alpha_k = b.pow(alpha_c, k);
        let mut n_acc = Affine::constant(bfe!(0));
        let mut z_acc = one;
        let mut sw = Affine::constant(bfe!(0));
        let mut w_acc = Affine::constant(bfe!(0));
        for u in 0..shape.t(c) {
            let record = &records[LEAF_RECORD * u..LEAF_RECORD * (u + 1)];
            let [x, y, big_x, flag] = [record[0], record[1], record[2], record[3]];
            let leaf = &leaves[(LEAF_HEADER + 3 * k) * u + LEAF_HEADER..];
            let value = |b: &mut Builder, j: usize| xfe(b, &leaf[3 * j..3 * j + 3]);

            // the fold F, and the answer a = c·F with c = (α^k/y - 1)/k
            let mut fold = Affine::constant(bfe!(0));
            if let Some(quotients) = quotients {
                let (psi, pp, nu) = (
                    round_scalar(c - 1, 0),
                    round_scalar(c - 1, 1),
                    round_scalar(c - 1, 2),
                );
                let x_inverse = b.inv(x, Some(flag));
                let a = b.mul(alpha_c, x_inverse);
                let s = b.mul(psi, x);
                let mut c_j = b.mul(pp, big_x);
                let (_, _, z_prev, _) = previous.unwrap();
                for j in (0..k).rev() {
                    let w = omega.mod_pow(j as u64);
                    let q = quotients[k * u + j];
                    let denominator = b.mul(a.plus(-w), s.scale(-w).plus(bfe!(1)));
                    let factor = b.mul(q, c_j.scale(-bfe!(1)).plus(bfe!(1)));
                    let term = b.div(factor.scale(w), denominator);
                    fold = b.add(fold, term);
                    if j > 0 {
                        c_j = b.mul(c_j, nu);
                    }

                    // (g - Z q)/(γ - z) with -Z of the previous round
                    let g = value(b, j);
                    let zq = b.mul(z_prev, q);
                    let numerator = b.add(g, zq);
                    let point = b.sub(gamma, x.scale(w));
                    let term = b.div(numerator, point);
                    w_acc = b.add(w_acc, term);
                }
                let difference = b.sub(gamma_k, y);
                let sw_term = b.inv(difference, Some(flag));
                sw = b.add(sw, sw_term);
            } else {
                for j in 0..k {
                    let w = omega.mod_pow(j as u64);
                    let z = x.scale(w);
                    let v = value(b, j);
                    let vz = b.mul(v, z);
                    let point = b.sub(alpha_c, z);
                    let term = b.div(vz, point);
                    fold = b.add(fold, term);
                }
            }
            let y_inverse = b.inv(y, Some(flag));
            let ratio = b.mul(alpha_k, y_inverse);
            let factor = b.sub(ratio, flag).scale(inv_k);
            let answer = b.mul(factor, fold);

            // b = A(γ) - a, added to N as b/(γ - y); Z gets γ - y
            let flagged_a = b.mul(flag, a_gamma);
            let diff = b.sub(flagged_a, answer);
            let gamma_minus_y = b.sub(gamma, y);
            let node = b.div(diff, gamma_minus_y);
            n_acc = b.add(n_acc, node);
            let factor = b.mul(flag, gamma_minus_y.plus(-bfe!(1)));
            z_acc = b.mul(z_acc, factor.plus(bfe!(1)));
        }

        if let Some((a_prev, n_prev, _, m_prev)) = previous {
            // SW·kγ^(k-1)·A(γ) + N - W = M
            let sw_ck = b.mul(sw, ck);
            let lhs = b.mul(sw_ck, a_prev);
            let lhs = b.add(lhs, n_prev);
            let lhs = b.sub(lhs, w_acc);
            let check = b.sub(lhs, m_prev);
            b.assert_zero(check);
        }
        match rounds.get(c) {
            None => {
                let h_gamma = b.horner(h, gamma);
                let check = b.sub(h_gamma, n_acc);
                b.assert_zero(check);
            }
            Some((_, m, ood)) => {
                for pair in ood.chunks(2) {
                    let (point, answer) = (pair[0], pair[1]);
                    let difference = b.sub(gamma, point);
                    z_acc = b.mul(z_acc, difference);
                    let numerator = b.sub(a_gamma, answer);
                    let term = b.div(numerator, difference);
                    n_acc = b.add(n_acc, term);
                }
                let m_gamma = b.horner(m, gamma);
                previous = Some((a_gamma, n_acc, z_acc.scale(-bfe!(1)), m_gamma));
            }
        }
    }

    // DEEP, as the main loop of `StarkVerify` checks it.
    let s = |i: usize| scalars[i];
    let term = shape.key.term;
    for q in 0..shape.t0() {
        let row = &deep_rows[DEEP_ROW * q..DEEP_ROW * (q + 1)];
        let batched = xfe(b, &row[..3]);
        let x = row[3];
        // the weights are negated
        let quotient = |b: &mut Builder, weights: usize, first: usize| {
            let mut acc = Affine::constant(bfe!(0));
            for i in 0..NUM_SEGMENT_WEIGHTS {
                let segment = segments[NUM_SEGMENTS * q + first + i];
                let product = b.mul(s(weights + i), segment);
                acc = b.add(acc, product);
            }
            acc.scale(-bfe!(1))
        };
        let quotient_p = quotient(b, scalar::W_P, 0);
        let quotient_r = quotient(b, scalar::W_R, 1);
        let deep = |b: &mut Builder, ood: Affine, value: Affine, point: Affine| {
            let numerator = b.sub(ood, value);
            let denominator = b.sub(point, x);
            b.div(numerator, denominator)
        };
        let d0 = deep(b, s(scalar::B_CURR), batched, s(scalar::XI));
        let d1 = deep(b, s(scalar::B_NEXT), batched, s(scalar::XI_NEXT));
        let d1 = b.mul(d1, s(scalar::W_NEXT));
        let d2 = deep(b, s(scalar::Q_P), quotient_p, s(scalar::P));
        let d3 = deep(b, s(scalar::Q_R), quotient_r, s(scalar::R));
        let sum = b.add(d0, d1);
        let sum = b.add(sum, d2);
        let mut sum = b.add(sum, d3);
        if let Some(term) = term {
            let mut by_point = Affine::constant(bfe!(0));
            for (g, array) in arrays.iter().enumerate() {
                let minus_point = s(scalar::MINUS_POINTS + g);
                let denominator = b.add(x, minus_point);
                let quotient = b.div(array[q], denominator);
                by_point = b.add(by_point, quotient);
            }
            let factor = match term.e {
                1 => one,
                2 | 3 => {
                    let t = b.mul(s(scalar::PSI_TERM), x);
                    let inner = if term.e == 3 { t.plus(bfe!(1)) } else { one };
                    let product = b.mul(t, inner);
                    product.plus(bfe!(1))
                }
                e => panic!("no term with e = {e}"),
            };
            let term_value = b.mul(factor, by_point);
            sum = b.add(sum, term_value);
        }
        let revealed_value = xfe(b, &revealed[REVEALED * q..REVEALED * q + 3]);
        let check = b.sub(sum, revealed_value);
        b.assert_zero(check);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::verifier::plonk::prover::Circuit;

    /// Prints the sizes of the circuits of the two keys of the harness of
    /// triton-autoresearch (`plonk` in `harness/src/programs.rs`): padded
    /// height 2^20 without a term, and 2^18 with 2 groups of exponent 3, on
    /// 2^16 rows, with the number m of input rows that fits the larger
    /// input, `3m ≥ N_κ` for both.
    #[test]
    fn print_circuit_sizes() {
        use super::super::air_inputs::NUM_AUX;
        use super::super::air_inputs::NUM_CIRCUIT_INPUTS;
        use super::super::air_inputs::NUM_MAIN;
        use triton_vm::challenges::Challenges;
        use triton_vm::table::master_table::MasterAuxTable;

        println!(
            "{NUM_MAIN} main and {NUM_AUX} auxiliary columns, {} challenges, \
             {} constraints; NUM_CIRCUIT_INPUTS = {NUM_CIRCUIT_INPUTS}",
            Challenges::COUNT,
            MasterAuxTable::NUM_CONSTRAINTS,
        );
        let stark = Stark::default();

        // Every key fits the record: at most `MAX_REGIONS` regions and
        // `MAX_SCALARS` scalars, for every padded height and term.
        use super::super::air_inputs::record::MAX_REGIONS;
        use super::super::air_inputs::record::MAX_SCALARS;
        use triton_vm::low_degree_test::LowDegreeTest;
        let mut most = (0, 0);
        for log2_padded_height in 8..=28 {
            let Ok(stir) = stark.stir(1 << log2_padded_height) else {
                continue;
            };
            let term = Some(Term {
                groups: scalar::MAX_GROUPS,
                e: 3,
            });
            let shape = Shape::new(
                &stark,
                Key {
                    log2_padded_height,
                    term,
                },
            );
            assert_eq!(stir.num_first_round_queries(), shape.t0());
            most.0 = most.0.max(shape.regions().len());
            most.1 = most.1.max(shape.num_scalars());
        }
        println!("at most {} regions and {} scalars", most.0, most.1);
        assert!(most.0 <= MAX_REGIONS && most.1 <= MAX_SCALARS);

        let keys = [
            Key {
                log2_padded_height: 20,
                term: None,
            },
            Key {
                log2_padded_height: 18,
                term: Some(Term { groups: 2, e: 3 }),
            },
        ];
        let shapes = keys.map(|key| Shape::new(&stark, key));
        let num_inputs = shapes
            .each_ref()
            .map(|shape| NUM_CIRCUIT_INPUTS + shape.num_cells());
        let m = num_inputs.iter().max().unwrap().div_ceil(3);
        println!("m = {m}, 3m = {}", 3 * m);
        for (shape, n_kappa) in shapes.iter().zip(num_inputs) {
            assert!(n_kappa <= 3 * m);
            let circuit = Circuit::with_shape(16, m, shape);
            println!(
                "{:?}: rounds {:?}, final t {} len {}; {} cells, N_κ = {n_kappa}; \
                 {} gates, {} rows of 2^16",
                shape.key,
                shape.rounds,
                shape.final_t,
                shape.final_len,
                shape.num_cells(),
                circuit.num_gates(),
                circuit.num_rows(),
            );
        }
    }
}
