//! 8-byte NaN-boxed value representation, 16-byte compact pairs, and a
//! Cheney stop-and-copy semi-space nursery for `rmosh` (Wave 3 foundation).
//!
//! Layout (`u64`):
//! - Any IEEE 754 `f64` whose top 16 bits are **not** in `0x7FF8..=0x7FFF` is
//!   stored unboxed directly as its bit pattern.
//! - Canonical quiet NaN is stored as `CANONICAL_NAN = 0x7FF8_0000_0000_0000`.
//! - Quiet-NaN tag space (`top 16 bits`):
//!   - `0x7FF8` (`TAG_CANON_NAN`): canonical quiet NaN flonum
//!   - `0x7FF9` (`TAG_FIXNUM`): 48-bit signed integer (two's complement)
//!   - `0x7FFA` (`TAG_PAIR`): pointer to a 16-byte `CompactPair`
//!   - `0x7FFB` (`TAG_CONST`): immediate constants (`NIL`, `FALSE`, `TRUE`, `UNDEF`, `UNSPECIFIED`, `EOF`, `CHAR`)
//!   - `0x7FFC` (`TAG_SYMBOL`): interned `u32` symbol ID
//!   - `0x7FFD` (`TAG_VECTOR`): pointer to a nursery heap vector `[HEAP_TAG_VECTOR, len, elems...]`
//!   - `0x7FFE` (`TAG_CLOSURE`): pointer to a nursery heap closure `[HEAP_TAG_CLOSURE, meta, upvals...]`
//!   - `0x7FFF` (`TAG_FORWARD`): GC forwarding pointer (used only during collection)

use crate::objects::Object;

pub const PAYLOAD_MASK: u64 = 0x0000_FFFF_FFFF_FFFF;
pub const TAG_SHIFT: u32 = 48;

pub const TAG_CANON_NAN: u64 = 0x7FF8;
pub const TAG_FIXNUM: u64 = 0x7FF9;
pub const TAG_PAIR: u64 = 0x7FFA;
pub const TAG_CONST: u64 = 0x7FFB;
pub const TAG_SYMBOL: u64 = 0x7FFC;
pub const TAG_VECTOR: u64 = 0x7FFD;
pub const TAG_CLOSURE: u64 = 0x7FFE;
pub const TAG_FORWARD: u64 = 0x7FFF;

pub const QNAN_BASE: u64 = TAG_CANON_NAN << TAG_SHIFT;
pub const FIXNUM_BASE: u64 = TAG_FIXNUM << TAG_SHIFT;
pub const PAIR_BASE: u64 = TAG_PAIR << TAG_SHIFT;
pub const CONST_BASE: u64 = TAG_CONST << TAG_SHIFT;
pub const SYMBOL_BASE: u64 = TAG_SYMBOL << TAG_SHIFT;
pub const VECTOR_BASE: u64 = TAG_VECTOR << TAG_SHIFT;
pub const CLOSURE_BASE: u64 = TAG_CLOSURE << TAG_SHIFT;
pub const FORWARD_BASE: u64 = TAG_FORWARD << TAG_SHIFT;

pub const FIXNUM_MIN: i64 = -(1_i64 << 47);
pub const FIXNUM_MAX: i64 = (1_i64 << 47) - 1;

const CONST_NIL: u64 = 0;
const CONST_FALSE: u64 = 1;
const CONST_TRUE: u64 = 2;
const CONST_UNDEF: u64 = 3;
const CONST_UNSPECIFIED: u64 = 4;
const CONST_EOF: u64 = 5;
const CONST_CHAR_FLAG: u64 = 1 << 32;

const HEAP_TAG_VECTOR: u64 = 1;
const HEAP_TAG_CLOSURE: u64 = 2;

/// 8-byte NaN-boxed Scheme value.
#[repr(transparent)]
#[derive(Copy, Clone, PartialEq, Eq)]
pub struct Obj(pub u64);

impl std::fmt::Debug for Obj {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if self.is_flonum() {
            write!(f, "Flonum({})", self.to_f64())
        } else if self.is_fixnum() {
            write!(f, "Fixnum({})", self.to_fixnum())
        } else if self.is_nil() {
            write!(f, "Nil")
        } else if self.is_bool() {
            write!(f, "Bool({})", self.to_bool())
        } else if self.is_char() {
            write!(f, "Char({:?})", self.to_char())
        } else if self.is_symbol() {
            write!(f, "Symbol({})", self.to_symbol_id())
        } else if self.is_pair() {
            write!(f, "Pair({:#x})", self.raw_payload())
        } else if self.is_vector() {
            write!(f, "Vector({:#x})", self.raw_payload())
        } else if self.is_closure() {
            write!(f, "Closure({:#x})", self.raw_payload())
        } else if *self == Self::EOF {
            write!(f, "Eof")
        } else if *self == Self::UNSPECIFIED {
            write!(f, "Unspecified")
        } else {
            write!(f, "Obj({:#018x})", self.0)
        }
    }
}

impl Obj {
    pub const NIL: Self = Self(CONST_BASE | CONST_NIL);
    pub const FALSE: Self = Self(CONST_BASE | CONST_FALSE);
    pub const TRUE: Self = Self(CONST_BASE | CONST_TRUE);
    pub const UNDEF: Self = Self(CONST_BASE | CONST_UNDEF);
    pub const UNSPECIFIED: Self = Self(CONST_BASE | CONST_UNSPECIFIED);
    pub const EOF: Self = Self(CONST_BASE | CONST_EOF);

    #[inline(always)]
    pub const fn tag(self) -> u64 {
        self.0 >> TAG_SHIFT
    }

    #[inline(always)]
    pub const fn raw_payload(self) -> u64 {
        self.0 & PAYLOAD_MASK
    }

    #[inline(always)]
    pub fn from_f64(x: f64) -> Self {
        let bits = x.to_bits();
        // Canonicalize any NaN into `TAG_CANON_NAN` so it never collides with our tag space.
        if x.is_nan() {
            Self(QNAN_BASE)
        } else {
            Self(bits)
        }
    }

    #[inline(always)]
    pub fn to_f64(self) -> f64 {
        debug_assert!(self.is_flonum());
        f64::from_bits(self.0)
    }

    #[inline(always)]
    pub const fn is_flonum(self) -> bool {
        self.tag() < TAG_FIXNUM || self.tag() > TAG_FORWARD
    }

    #[inline(always)]
    pub fn try_from_fixnum(n: i64) -> Option<Self> {
        if (FIXNUM_MIN..=FIXNUM_MAX).contains(&n) {
            Some(Self::from_fixnum_unchecked(n))
        } else {
            None
        }
    }

    #[inline(always)]
    pub const fn from_fixnum_unchecked(n: i64) -> Self {
        Self(FIXNUM_BASE | ((n as u64) & PAYLOAD_MASK))
    }

    #[inline(always)]
    pub const fn is_fixnum(self) -> bool {
        self.tag() == TAG_FIXNUM
    }

    #[inline(always)]
    pub const fn to_fixnum(self) -> i64 {
        // Sign-extend from 48 bits to 64 bits.
        ((self.0 << 16) as i64) >> 16
    }

    #[inline(always)]
    pub const fn from_bool(b: bool) -> Self {
        if b {
            Self::TRUE
        } else {
            Self::FALSE
        }
    }

    #[inline(always)]
    pub const fn is_bool(self) -> bool {
        self.0 == Self::TRUE.0 || self.0 == Self::FALSE.0
    }

    #[inline(always)]
    pub const fn to_bool(self) -> bool {
        self.0 == Self::TRUE.0
    }

    #[inline(always)]
    pub const fn is_nil(self) -> bool {
        self.0 == Self::NIL.0
    }

    #[inline(always)]
    pub const fn from_char(c: char) -> Self {
        Self(CONST_BASE | CONST_CHAR_FLAG | (c as u64))
    }

    #[inline(always)]
    pub const fn is_char(self) -> bool {
        self.tag() == TAG_CONST && (self.0 & CONST_CHAR_FLAG) != 0
    }

    #[inline(always)]
    pub fn to_char(self) -> char {
        debug_assert!(self.is_char());
        char::from_u32(self.0 as u32).unwrap()
    }

    #[inline(always)]
    pub const fn from_symbol_id(id: u32) -> Self {
        Self(SYMBOL_BASE | (id as u64))
    }

    #[inline(always)]
    pub const fn is_symbol(self) -> bool {
        self.tag() == TAG_SYMBOL
    }

    #[inline(always)]
    pub const fn to_symbol_id(self) -> u32 {
        self.0 as u32
    }

    #[inline(always)]
    pub fn from_pair_ptr(ptr: *mut CompactPair) -> Self {
        let addr = ptr as u64;
        debug_assert!(addr <= PAYLOAD_MASK);
        Self(PAIR_BASE | addr)
    }

    #[inline(always)]
    pub const fn is_pair(self) -> bool {
        self.tag() == TAG_PAIR
    }

    #[inline(always)]
    pub const fn to_pair_ptr(self) -> *mut CompactPair {
        self.raw_payload() as *mut CompactPair
    }

    #[inline(always)]
    pub fn from_vector_ptr(ptr: *mut u64) -> Self {
        let addr = ptr as u64;
        debug_assert!(addr <= PAYLOAD_MASK);
        Self(VECTOR_BASE | addr)
    }

    #[inline(always)]
    pub const fn is_vector(self) -> bool {
        self.tag() == TAG_VECTOR
    }

    #[inline(always)]
    pub const fn to_vector_ptr(self) -> *mut u64 {
        self.raw_payload() as *mut u64
    }

    #[inline(always)]
    pub fn from_closure_ptr(ptr: *mut u64) -> Self {
        let addr = ptr as u64;
        debug_assert!(addr <= PAYLOAD_MASK);
        Self(CLOSURE_BASE | addr)
    }

    #[inline(always)]
    pub const fn is_closure(self) -> bool {
        self.tag() == TAG_CLOSURE
    }

    #[inline(always)]
    pub const fn to_closure_ptr(self) -> *mut u64 {
        self.raw_payload() as *mut u64
    }

    #[inline(always)]
    const fn from_forward_ptr(addr: u64) -> Self {
        Self(FORWARD_BASE | (addr & PAYLOAD_MASK))
    }

    #[inline(always)]
    const fn is_forward(self) -> bool {
        self.tag() == TAG_FORWARD
    }

    /// Best-effort conversion from a legacy 16-byte `Object` immediate value.
    pub fn try_from_object(obj: &Object) -> Option<Self> {
        match obj {
            Object::Fixnum(n) => Self::try_from_fixnum(*n as i64),
            Object::Flonum(fl) => Some(Self::from_f64(fl.value())),
            Object::True => Some(Self::TRUE),
            Object::False => Some(Self::FALSE),
            Object::Nil => Some(Self::NIL),
            Object::Unspecified => Some(Self::UNSPECIFIED),
            Object::Eof => Some(Self::EOF),
            Object::Char(c) => Some(Self::from_char(*c)),
            _ => None,
        }
    }

    /// Converts an immediate `Obj` back into a legacy `Object`.
    pub fn try_to_object(self) -> Option<Object> {
        if self.is_fixnum() {
            Some(Object::Fixnum(self.to_fixnum() as isize))
        } else if self.is_flonum() {
            Some(Object::Flonum(crate::numbers::Flonum::new(self.to_f64())))
        } else if self == Self::TRUE {
            Some(Object::True)
        } else if self == Self::FALSE {
            Some(Object::False)
        } else if self == Self::NIL {
            Some(Object::Nil)
        } else if self == Self::UNSPECIFIED {
            Some(Object::Unspecified)
        } else if self == Self::EOF {
            Some(Object::Eof)
        } else if self.is_char() {
            Some(Object::Char(self.to_char()))
        } else {
            None
        }
    }
}

/// 16-byte cons cell with zero header overhead (4.5× smaller than legacy `Pair`).
#[repr(C)]
#[derive(Copy, Clone, Debug)]
pub struct CompactPair {
    pub car: Obj,
    pub cdr: Obj,
}

/// Cheney stop-and-copy semi-space nursery for `CompactPair` and word-aligned
/// variable-size heap objects (vectors and closures).
pub struct Nursery {
    pair_from: Vec<CompactPair>,
    pair_to: Vec<CompactPair>,
    pair_top: usize,

    heap_from: Vec<u64>,
    heap_to: Vec<u64>,
    heap_top: usize,

    pub gc_count: usize,
}

impl Nursery {
    pub fn new(pair_cap: usize, heap_words: usize) -> Self {
        let zero_pair = CompactPair {
            car: Obj::NIL,
            cdr: Obj::NIL,
        };
        Self {
            pair_from: vec![zero_pair; pair_cap],
            pair_to: vec![zero_pair; pair_cap],
            pair_top: 0,
            heap_from: vec![0; heap_words],
            heap_to: vec![0; heap_words],
            heap_top: 0,
            gc_count: 0,
        }
    }

    #[inline(always)]
    pub fn can_alloc_pair(&self) -> bool {
        self.pair_top < self.pair_from.len()
    }

    #[inline(always)]
    pub fn alloc_pair_raw(&mut self, car: Obj, cdr: Obj) -> Option<Obj> {
        if self.pair_top >= self.pair_from.len() {
            return None;
        }
        let idx = self.pair_top;
        self.pair_top += 1;
        let slot = &mut self.pair_from[idx];
        slot.car = car;
        slot.cdr = cdr;
        Some(Obj::from_pair_ptr(slot as *mut CompactPair))
    }

    pub fn alloc_vector_raw(&mut self, elems: &[Obj]) -> Option<Obj> {
        let words = 2 + elems.len();
        if self.heap_top + words > self.heap_from.len() {
            return None;
        }
        let base = self.heap_top;
        self.heap_top += words;
        self.heap_from[base] = HEAP_TAG_VECTOR;
        self.heap_from[base + 1] = elems.len() as u64;
        for (i, &e) in elems.iter().enumerate() {
            self.heap_from[base + 2 + i] = e.0;
        }
        let ptr = unsafe { self.heap_from.as_mut_ptr().add(base) };
        Some(Obj::from_vector_ptr(ptr))
    }

    pub fn alloc_closure_raw(&mut self, meta: u64, upvals: &[Obj]) -> Option<Obj> {
        let words = 3 + upvals.len();
        if self.heap_top + words > self.heap_from.len() {
            return None;
        }
        let base = self.heap_top;
        self.heap_top += words;
        self.heap_from[base] = HEAP_TAG_CLOSURE;
        self.heap_from[base + 1] = meta;
        self.heap_from[base + 2] = upvals.len() as u64;
        for (i, &u) in upvals.iter().enumerate() {
            self.heap_from[base + 3 + i] = u.0;
        }
        let ptr = unsafe { self.heap_from.as_mut_ptr().add(base) };
        Some(Obj::from_closure_ptr(ptr))
    }

    /// Runs a stop-and-copy Cheney collection across both semi-spaces,
    /// updating every root pointer in place.
    pub fn collect(&mut self, roots: &mut [&mut Obj]) {
        self.gc_count += 1;
        let mut new_pair_top = 0usize;
        let mut new_heap_top = 0usize;

        for root in roots.iter_mut() {
            **root = Self::copy_obj(
                **root,
                &mut self.pair_to,
                &mut new_pair_top,
                &mut self.heap_to,
                &mut new_heap_top,
            );
        }

        // Cheney breadth-first scan over both to-spaces until fixed point.
        let mut pair_scan = 0usize;
        let mut heap_scan = 0usize;
        while pair_scan < new_pair_top || heap_scan < new_heap_top {
            while pair_scan < new_pair_top {
                let car = self.pair_to[pair_scan].car;
                let cdr = self.pair_to[pair_scan].cdr;
                let new_car = Self::copy_obj(
                    car,
                    &mut self.pair_to,
                    &mut new_pair_top,
                    &mut self.heap_to,
                    &mut new_heap_top,
                );
                let new_cdr = Self::copy_obj(
                    cdr,
                    &mut self.pair_to,
                    &mut new_pair_top,
                    &mut self.heap_to,
                    &mut new_heap_top,
                );
                self.pair_to[pair_scan].car = new_car;
                self.pair_to[pair_scan].cdr = new_cdr;
                pair_scan += 1;
            }

            while heap_scan < new_heap_top {
                let tag = self.heap_to[heap_scan];
                match tag {
                    HEAP_TAG_VECTOR => {
                        let len = self.heap_to[heap_scan + 1] as usize;
                        for i in 0..len {
                            let elem = Obj(self.heap_to[heap_scan + 2 + i]);
                            let moved = Self::copy_obj(
                                elem,
                                &mut self.pair_to,
                                &mut new_pair_top,
                                &mut self.heap_to,
                                &mut new_heap_top,
                            );
                            self.heap_to[heap_scan + 2 + i] = moved.0;
                        }
                        heap_scan += 2 + len;
                    }
                    HEAP_TAG_CLOSURE => {
                        let n_upvals = self.heap_to[heap_scan + 2] as usize;
                        for i in 0..n_upvals {
                            let uv = Obj(self.heap_to[heap_scan + 3 + i]);
                            let moved = Self::copy_obj(
                                uv,
                                &mut self.pair_to,
                                &mut new_pair_top,
                                &mut self.heap_to,
                                &mut new_heap_top,
                            );
                            self.heap_to[heap_scan + 3 + i] = moved.0;
                        }
                        heap_scan += 3 + n_upvals;
                    }
                    _ => unreachable!("corrupt nursery heap tag: {tag}"),
                }
            }
        }

        std::mem::swap(&mut self.pair_from, &mut self.pair_to);
        std::mem::swap(&mut self.heap_from, &mut self.heap_to);
        self.pair_top = new_pair_top;
        self.heap_top = new_heap_top;
    }

    #[inline(always)]
    fn copy_obj(
        obj: Obj,
        pair_to: &mut [CompactPair],
        new_pair_top: &mut usize,
        heap_to: &mut [u64],
        new_heap_top: &mut usize,
    ) -> Obj {
        if obj.is_pair() {
            let src = obj.to_pair_ptr();
            unsafe {
                if (*src).car.is_forward() {
                    return Obj::from_pair_ptr((*src).car.raw_payload() as *mut CompactPair);
                }
                let dst_idx = *new_pair_top;
                *new_pair_top += 1;
                pair_to[dst_idx] = *src;
                let dst_ptr = &mut pair_to[dst_idx] as *mut CompactPair;
                (*src).car = Obj::from_forward_ptr(dst_ptr as u64);
                Obj::from_pair_ptr(dst_ptr)
            }
        } else if obj.is_vector() {
            let src = obj.to_vector_ptr();
            unsafe {
                let first = Obj(*src);
                if first.is_forward() {
                    return Obj::from_vector_ptr(first.raw_payload() as *mut u64);
                }
                let len = *src.add(1) as usize;
                let words = 2 + len;
                let dst_idx = *new_heap_top;
                *new_heap_top += words;
                let dst_ptr = heap_to.as_mut_ptr().add(dst_idx);
                std::ptr::copy_nonoverlapping(src, dst_ptr, words);
                *src = Obj::from_forward_ptr(dst_ptr as u64).0;
                Obj::from_vector_ptr(dst_ptr)
            }
        } else if obj.is_closure() {
            let src = obj.to_closure_ptr();
            unsafe {
                let first = Obj(*src);
                if first.is_forward() {
                    return Obj::from_closure_ptr(first.raw_payload() as *mut u64);
                }
                let n_upvals = *src.add(2) as usize;
                let words = 3 + n_upvals;
                let dst_idx = *new_heap_top;
                *new_heap_top += words;
                let dst_ptr = heap_to.as_mut_ptr().add(dst_idx);
                std::ptr::copy_nonoverlapping(src, dst_ptr, words);
                *src = Obj::from_forward_ptr(dst_ptr as u64).0;
                Obj::from_closure_ptr(dst_ptr)
            }
        } else {
            obj
        }
    }

    pub fn pairs_used(&self) -> usize {
        self.pair_top
    }

    pub fn heap_words_used(&self) -> usize {
        self.heap_top
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sizes_match_compact_layout() {
        assert_eq!(std::mem::size_of::<Obj>(), 8);
        assert_eq!(std::mem::size_of::<CompactPair>(), 16);
    }

    #[test]
    fn flonum_and_nan_canonicalization() {
        for &x in &[0.0_f64, -0.0, 1.5, -42.25, f64::INFINITY, f64::NEG_INFINITY] {
            let o = Obj::from_f64(x);
            assert!(o.is_flonum());
            assert_eq!(o.to_f64().to_bits(), x.to_bits());
        }
        let nan_obj = Obj::from_f64(f64::NAN);
        assert!(nan_obj.is_flonum());
        assert!(nan_obj.to_f64().is_nan());
        assert_eq!(nan_obj.0, QNAN_BASE);
    }

    #[test]
    fn fixnum_bounds_and_sign_extension() {
        for &n in &[FIXNUM_MIN, -123456, -1, 0, 1, 123456, FIXNUM_MAX] {
            let o = Obj::try_from_fixnum(n).expect("fits in 48-bit fixnum");
            assert!(o.is_fixnum());
            assert!(!o.is_flonum());
            assert_eq!(o.to_fixnum(), n);
        }
        assert!(Obj::try_from_fixnum(FIXNUM_MIN - 1).is_none());
        assert!(Obj::try_from_fixnum(FIXNUM_MAX + 1).is_none());
    }

    #[test]
    fn immediate_constants_and_symbols() {
        assert!(Obj::NIL.is_nil());
        assert!(Obj::TRUE.is_bool() && Obj::TRUE.to_bool());
        assert!(Obj::FALSE.is_bool() && !Obj::FALSE.to_bool());
        let ch = Obj::from_char('λ');
        assert!(ch.is_char());
        assert_eq!(ch.to_char(), 'λ');
        let sym = Obj::from_symbol_id(42);
        assert!(sym.is_symbol());
        assert_eq!(sym.to_symbol_id(), 42);
    }

    #[test]
    fn object_roundtrip_immediates() {
        let samples = [
            Object::Fixnum(0),
            Object::Fixnum(-999),
            Object::True,
            Object::False,
            Object::Nil,
            Object::Unspecified,
            Object::Eof,
            Object::Char('α'),
        ];
        for orig in samples {
            let boxed = Obj::try_from_object(&orig).expect("immediate converts");
            let back = boxed.try_to_object().expect("converts back");
            assert_eq!(orig, back);
        }
    }

    #[test]
    fn nursery_cheney_gc_preserves_live_graph_and_reclaims_garbage() {
        let mut nursery = Nursery::new(64, 64);

        // Allocate garbage pairs first.
        for i in 0..30 {
            let _ = nursery.alloc_pair_raw(Obj::from_fixnum_unchecked(i), Obj::NIL);
        }

        // Allocate a live shared pair referenced twice (tests forwarding pointer!).
        let shared = nursery
            .alloc_pair_raw(Obj::from_fixnum_unchecked(7), Obj::from_fixnum_unchecked(9))
            .unwrap();
        let mut root_pair = nursery.alloc_pair_raw(shared, shared).unwrap();
        let mut root_vec = nursery
            .alloc_vector_raw(&[shared, Obj::from_f64(3.25)])
            .unwrap();

        nursery.collect(&mut [&mut root_pair, &mut root_vec]);
        assert_eq!(nursery.gc_count, 1);
        assert_eq!(nursery.pairs_used(), 2); // Only `root_pair` + `shared` survive!

        unsafe {
            let rp = &*root_pair.to_pair_ptr();
            // Sharing must be preserved after Cheney forwarding.
            assert_eq!(rp.car, rp.cdr);
            let sp = &*rp.car.to_pair_ptr();
            assert_eq!(sp.car.to_fixnum(), 7);
            assert_eq!(sp.cdr.to_fixnum(), 9);

            let vp = root_vec.to_vector_ptr();
            assert_eq!(*vp.add(1), 2);
            assert_eq!(*vp.add(2), rp.car.0);
            assert_eq!(Obj(*vp.add(3)).to_f64(), 3.25);
        }
    }
}
