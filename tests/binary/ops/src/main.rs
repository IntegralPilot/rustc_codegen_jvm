#![allow(internal_features)]
#![feature(f16)]
#![feature(f128)]
#![feature(core_intrinsics)]
#![feature(disjoint_bitor)]
#![feature(funnel_shifts)]
#![feature(signed_bigint_helpers)]
#![feature(try_trait_v2)]
#![feature(uint_carryless_mul)]
#![feature(ergonomic_clones)]

macro_rules! test_comparisons {
    ($type:ty, $a:expr, $b:expr, $c:expr, $d:expr, $zero:expr, $nzero:expr) => {
        assert!($a == $b, concat!(stringify!($type), ": a == b"));
        assert!($a != $c, concat!(stringify!($type), ": a != c"));
        assert!($a < $c, concat!(stringify!($type), ": a < c"));
        assert!($a <= $b, concat!(stringify!($type), ": a <= b"));
        assert!($c > $a, concat!(stringify!($type), ": c > a"));
        assert!($a >= $b, concat!(stringify!($type), ": a >= b"));
        assert!($d < $a, concat!(stringify!($type), ": d < a"));
    };
}

macro_rules! test_comparisons_float {
    ($type:ty, $a:expr, $b:expr, $c:expr, $d:expr, $zero:expr, $nzero:expr, $nan:expr) => {
        assert!($a == $b, concat!(stringify!($type), ": a == b"));
        assert!($a != $c, concat!(stringify!($type), ": a != c"));
        assert!($a < $c, concat!(stringify!($type), ": a < c"));
        assert!($a <= $b, concat!(stringify!($type), ": a <= b"));
        assert!($c > $a, concat!(stringify!($type), ": c > a"));
        assert!($a >= $b, concat!(stringify!($type), ": a >= b"));
        assert!($d < $a, concat!(stringify!($type), ": d < a"));
        assert!($zero == $nzero, concat!(stringify!($type), ": 0.0 == -0.0"));
        assert!(
            !$nan.eq(&$nan),
            concat!(stringify!($type), ": !(nan == nan)")
        );
        assert!($nan != $nan, concat!(stringify!($type), ": nan != nan"));
    };
}

macro_rules! test_binary_ops {
    ($type:ty, $a:expr, $b:expr, $zero:expr, $and:expr, $or:expr, $xor:expr) => {
        assert!(($a & $b) == $and, concat!(stringify!($type), ": a & b"));
        assert!(($a | $b) == $or, concat!(stringify!($type), ": a | b"));
        assert!(($a ^ $b) == $xor, concat!(stringify!($type), ": a ^ b"));
        assert!(($a & $zero) == $zero, concat!(stringify!($type), ": a & 0"));
        assert!(($a | $zero) == $a, concat!(stringify!($type), ": a | 0"));
        assert!(($a ^ $zero) == $a, concat!(stringify!($type), ": a ^ 0"));
    };
}

macro_rules! test_ops {
    ($type:ty, $a:expr, $b:expr, $zero:expr, $add:expr, $sub:expr, $mul:expr, $div:expr) => {
        assert!($a + $b == $add, concat!(stringify!($type), ": a + b"));
        assert!($a - $b == $sub, concat!(stringify!($type), ": a - b"));
        assert!($a * $b == $mul, concat!(stringify!($type), ": a * b"));
        assert!($a / $b == $div, concat!(stringify!($type), ": a / b"));
        assert!($a + $zero == $a, concat!(stringify!($type), ": a + 0"));
        assert!($a - $zero == $a, concat!(stringify!($type), ": a - 0"));
        assert!($a * $zero == $zero, concat!(stringify!($type), ": a * 0"));
    };
}

#[inline(never)]
fn sparse_switch(value: i32) -> i32 {
    match value {
        -1000 => 10,
        0 => 20,
        1000 => 30,
        _ => 40,
    }
}

#[inline(never)]
fn opaque_f128(value: f128) -> f128 {
    value
}

#[inline(never)]
fn runtime_needs_drop<T>() -> bool {
    core::mem::needs_drop::<T>()
}

#[derive(Clone, Copy)]
struct LookupPair(u8, u8);

const fn build_lookup_table() -> [LookupPair; 256] {
    let mut table = [LookupPair(0, 0); 256];
    let mut index = 0;
    while index < table.len() {
        table[index] = LookupPair(index as u8, (index as u8).wrapping_mul(3));
        index += 1;
    }
    table
}

const LOOKUP_TABLE: [LookupPair; 256] = build_lookup_table();

#[inline(never)]
fn read_large_constant(index: usize) -> (u8, u8) {
    (LOOKUP_TABLE[index].0, LOOKUP_TABLE[index].1)
}

#[inline(never)]
fn mutate_large_constant_copy(index: usize) -> u8 {
    let mut table = LOOKUP_TABLE;
    assert!(table[index].0 == index as u8);
    table[index].0 = 211;
    table[index].0
}

fn large_constant_value_semantics() {
    assert!(read_large_constant(37) == (37, 111));
    assert!(mutate_large_constant_copy(37) == 211);
    assert!(mutate_large_constant_copy(37) == 211);
    assert!(
        read_large_constant(37) == (37, 111),
        "a mutable constant copy must not modify a shared read-only table"
    );
}

fn fixed_array_pattern_checks_every_element() {
    let bytes = [0_u8, 0xae, 0, 0, 0, 0, 0, 0, 0, 0, 0xff, 0xff, 1, 2, 3, 4];
    assert!(!matches!(
        bytes,
        [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0xff, 0xff, _, _, _, _]
    ));
    assert!(matches!(
        bytes,
        [0, 0xae, 0, 0, 0, 0, 0, 0, 0, 0, 0xff, 0xff, 1, 2, 3, 4]
    ));
}

macro_rules! opaque_integer {
    ($name:ident, $type:ty) => {
        #[inline(never)]
        fn $name(value: $type) -> $type {
            value
        }
    };
}

opaque_integer!(opaque_i8, i8);
opaque_integer!(opaque_u8, u8);
opaque_integer!(opaque_i16, i16);
opaque_integer!(opaque_u16, u16);
opaque_integer!(opaque_i32, i32);
opaque_integer!(opaque_u32, u32);
opaque_integer!(opaque_i64, i64);
opaque_integer!(opaque_u64, u64);
opaque_integer!(opaque_i128, i128);
opaque_integer!(opaque_u128, u128);
opaque_integer!(opaque_isize, isize);
opaque_integer!(opaque_usize, usize);

#[inline(never)]
fn opaque_f16(value: f16) -> f16 {
    value
}

#[inline(never)]
fn opaque_f32(value: f32) -> f32 {
    value
}

#[inline(never)]
fn opaque_f64(value: f64) -> f64 {
    value
}

fn runtime_integer_ops() {
    assert!(
        opaque_u8(u8::MAX).wrapping_add(opaque_u8(1)) == 0,
        "u8 wrapping add"
    );
    assert!(
        opaque_u8(0).wrapping_sub(opaque_u8(1)) == u8::MAX,
        "u8 wrapping sub"
    );
    assert!(
        opaque_u8(200).wrapping_mul(opaque_u8(2)) == 144,
        "u8 wrapping mul"
    );
    assert!(opaque_u8(250) / opaque_u8(3) == 83, "u8 division");
    assert!(opaque_u8(250) % opaque_u8(3) == 1, "u8 remainder");
    assert!((opaque_u8(1) << opaque_u32(7)) == 128, "u8 shift left");
    assert!(
        (opaque_u8(128) >> opaque_u32(7)) == 1,
        "u8 logical shift right"
    );
    assert!(!opaque_u8(0) == u8::MAX, "u8 not");
    assert!(opaque_u8(u8::MAX) > opaque_u8(1), "u8 unsigned ordering");

    assert!(
        opaque_i8(i8::MAX).wrapping_add(opaque_i8(1)) == i8::MIN,
        "i8 wrapping add"
    );
    assert!(
        opaque_i8(i8::MIN).wrapping_sub(opaque_i8(1)) == i8::MAX,
        "i8 wrapping sub"
    );
    assert!(
        opaque_i8(100).wrapping_mul(opaque_i8(3)) == 44,
        "i8 wrapping mul"
    );
    assert!(opaque_i8(-100) / opaque_i8(3) == -33, "i8 division");
    assert!(opaque_i8(-100) % opaque_i8(3) == -1, "i8 remainder");
    assert!(
        (opaque_i8(-128) >> opaque_u32(7)) == -1,
        "i8 arithmetic shift right"
    );

    assert!(
        opaque_u16(u16::MAX).wrapping_add(opaque_u16(1)) == 0,
        "u16 wrapping add"
    );
    assert!(
        opaque_u16(50_000).wrapping_mul(opaque_u16(2)) == 34_464,
        "u16 wrapping mul"
    );
    assert!(
        opaque_u16(u16::MAX) / opaque_u16(257) == 255,
        "u16 division"
    );
    assert!(
        opaque_u16(u16::MAX) > opaque_u16(1),
        "u16 unsigned ordering"
    );
    assert!(
        opaque_i16(i16::MAX).wrapping_add(opaque_i16(1)) == i16::MIN,
        "i16 wrapping add"
    );
    assert!(
        opaque_i16(-30_000) / opaque_i16(7) == -4_285,
        "i16 division"
    );
    assert!(opaque_i16(-30_000) % opaque_i16(7) == -5, "i16 remainder");

    assert!(
        opaque_u32(u32::MAX).wrapping_add(opaque_u32(1)) == 0,
        "u32 wrapping add"
    );
    assert!(
        opaque_u32(0).wrapping_sub(opaque_u32(1)) == u32::MAX,
        "u32 wrapping sub"
    );
    assert!(
        opaque_u32(0x8000_0000) / opaque_u32(2) == 0x4000_0000,
        "u32 unsigned division"
    );
    assert!(
        opaque_u32(u32::MAX) % opaque_u32(10) == 5,
        "u32 unsigned remainder"
    );
    assert!(
        opaque_u32(u32::MAX) > opaque_u32(i32::MAX as u32),
        "u32 unsigned ordering"
    );
    assert!(
        (opaque_u32(0x8000_0000) >> opaque_u32(31)) == 1,
        "u32 logical shift right"
    );
    assert!(
        opaque_i32(i32::MAX).wrapping_add(opaque_i32(1)) == i32::MIN,
        "i32 wrapping add"
    );
    assert!(
        opaque_i32(i32::MIN) / opaque_i32(2) == -1_073_741_824,
        "i32 division"
    );

    assert!(
        opaque_u64(u64::MAX).wrapping_add(opaque_u64(1)) == 0,
        "u64 wrapping add"
    );
    assert!(
        opaque_u64(0).wrapping_sub(opaque_u64(1)) == u64::MAX,
        "u64 wrapping sub"
    );
    assert!(
        opaque_u64(1u64 << 63) / opaque_u64(2) == 1u64 << 62,
        "u64 unsigned division"
    );
    assert!(
        opaque_u64(u64::MAX) % opaque_u64(10) == 5,
        "u64 unsigned remainder"
    );
    assert!(
        opaque_u64(u64::MAX) > opaque_u64(i64::MAX as u64),
        "u64 unsigned ordering"
    );
    assert!(
        (opaque_u64(1u64 << 63) >> opaque_u32(63)) == 1,
        "u64 logical shift right"
    );
    let (low, carry) = opaque_u64(u64::MAX).carrying_mul_add(
        opaque_u64(2),
        opaque_u64(0),
        opaque_u64(1),
    );
    assert!(low == u64::MAX && carry == 1, "u64 carrying multiply-add");
    let mut filled = [1_u8, 2, 3, 4];
    filled.fill(9);
    assert!(filled == [9, 9, 9, 9], "u8 slice fill");
    let (mut left, mut right) = (11_i32, 29_i32);
    core::mem::swap(&mut left, &mut right);
    assert!(left == 29 && right == 11, "typed non-overlapping swap");
    assert!(
        opaque_i64(i64::MAX).wrapping_add(opaque_i64(1)) == i64::MIN,
        "i64 wrapping add"
    );

    let u128_high = opaque_u128((1u128 << 127) + 17);
    assert!(
        u128_high > opaque_u128(i128::MAX as u128),
        "u128 unsigned ordering"
    );
    assert!(
        u128_high / opaque_u128(3) == ((1u128 << 127) + 17) / 3,
        "u128 division"
    );
    assert!(
        u128_high % opaque_u128(3) == ((1u128 << 127) + 17) % 3,
        "u128 remainder"
    );
    assert!(
        opaque_u128(u128::MAX).wrapping_add(opaque_u128(1)) == 0,
        "u128 wrapping add"
    );
    assert!(
        opaque_u128(1u128 << 100).wrapping_mul(opaque_u128(1u128 << 40)) == 0,
        "u128 wrapping mul"
    );
    assert!(
        opaque_u128(0x1234_5678_9abc_def0_1357_9bdf_2468_ace0)
            .wrapping_mul(opaque_u128(0x0fed_cba9_8765_4321_1111_2222_3333_4444))
            == 0x1234_5678_9abc_def0_1357_9bdf_2468_ace0u128
                .wrapping_mul(0x0fed_cba9_8765_4321_1111_2222_3333_4444),
        "u128 full-limb wrapping mul"
    );
    assert!(
        (opaque_u128(1) << opaque_u32(100)) == 1u128 << 100,
        "u128 shift left"
    );
    assert!((u128_high >> opaque_u32(127)) == 1, "u128 shift right");
    assert!(!opaque_u128(0) == u128::MAX, "u128 not");

    assert!(
        opaque_i128(i128::MAX).wrapping_add(opaque_i128(1)) == i128::MIN,
        "i128 wrapping add"
    );
    assert!(
        opaque_i128(i128::MIN).wrapping_sub(opaque_i128(1)) == i128::MAX,
        "i128 wrapping sub"
    );
    assert!(
        opaque_i128(-((1i128 << 100) + 17)) / opaque_i128(3) == -((1i128 << 100) + 17) / 3,
        "i128 division"
    );
    assert!(
        opaque_i128(-((1i128 << 100) + 17)) % opaque_i128(3) == -((1i128 << 100) + 17) % 3,
        "i128 remainder"
    );
    assert!(
        (opaque_i128(-1) >> opaque_u32(100)) == -1,
        "i128 arithmetic shift right"
    );

    let (wrapped_u8, overflow_u8) = opaque_u8(u8::MAX).overflowing_add(opaque_u8(1));
    assert!(wrapped_u8 == 0 && overflow_u8, "u8 overflowing add");
    let (wrapped_i128, overflow_i128) = opaque_i128(i128::MAX).overflowing_add(opaque_i128(1));
    assert!(
        wrapped_i128 == i128::MIN && overflow_i128,
        "i128 overflowing add"
    );
    let (wrapped_u128, overflow_u128) = opaque_u128(u128::MAX).overflowing_mul(opaque_u128(2));
    assert!(
        wrapped_u128 == u128::MAX - 1 && overflow_u128,
        "u128 overflowing mul"
    );
    let (wrapped_i128_mul, overflow_i128_mul) =
        opaque_i128(i128::MAX).overflowing_mul(opaque_i128(2));
    assert!(
        wrapped_i128_mul == -2 && overflow_i128_mul,
        "i128 overflowing mul"
    );
}

macro_rules! test_division_intrinsics {
    ($opaque:ident, $type:ty, $exact:expr, $divisor:expr, $quotient:expr, $inexact:expr, $remainder:expr) => {{
        let divisor = $opaque($divisor as $type);
        unsafe {
            assert!(
                core::intrinsics::exact_div($opaque($exact as $type), divisor)
                    == $quotient as $type,
                concat!(stringify!($type), " exact_div")
            );
            assert!(
                core::intrinsics::unchecked_div($opaque($inexact as $type), divisor)
                    == ($inexact as $type) / ($divisor as $type),
                concat!(stringify!($type), " unchecked_div")
            );
            assert!(
                core::intrinsics::unchecked_rem($opaque($inexact as $type), divisor)
                    == $remainder as $type,
                concat!(stringify!($type), " unchecked_rem")
            );
        }
    }};
}

fn runtime_division_intrinsics() {
    test_division_intrinsics!(opaque_i8, i8, -120, 3, -40, -121, -1);
    test_division_intrinsics!(opaque_u8, u8, 240, 3, 80, 241, 1);
    test_division_intrinsics!(opaque_i16, i16, -30_000, 3, -10_000, -30_001, -1);
    test_division_intrinsics!(opaque_u16, u16, 60_000, 3, 20_000, 60_001, 1);
    test_division_intrinsics!(opaque_i32, i32, -1_200_000, 3, -400_000, -1_200_001, -1);
    test_division_intrinsics!(
        opaque_u32,
        u32,
        3_600_000_000,
        3,
        1_200_000_000,
        3_600_000_001,
        1
    );
    test_division_intrinsics!(
        opaque_i64,
        i64,
        -6_000_000_000,
        3,
        -2_000_000_000,
        -6_000_000_001,
        -1
    );
    test_division_intrinsics!(
        opaque_u64,
        u64,
        12_000_000_000,
        3,
        4_000_000_000,
        12_000_000_001,
        1
    );
    test_division_intrinsics!(
        opaque_i128,
        i128,
        -(1_i128 << 100),
        4,
        -(1_i128 << 98),
        -(1_i128 << 100) - 1,
        -1
    );
    test_division_intrinsics!(
        opaque_u128,
        u128,
        1_u128 << 127,
        4,
        1_u128 << 125,
        (1_u128 << 127) + 1,
        1
    );
    test_division_intrinsics!(opaque_isize, isize, -12_000, 3, -4_000, -12_001, -1);
    test_division_intrinsics!(opaque_usize, usize, 12_000, 3, 4_000, 12_001, 1);
}

macro_rules! test_bit_counts {
    ($opaque:ident, $type:ty) => {{
        let value = $opaque(0x34 as $type);
        assert!(
            value.count_ones() == 3,
            concat!(stringify!($type), " count ones")
        );
        assert!(
            value.count_zeros() == <$type>::BITS - 3,
            concat!(stringify!($type), " count zeros")
        );
        assert!(
            value.leading_zeros() == <$type>::BITS - 6,
            concat!(stringify!($type), " leading zeros")
        );
        assert!(
            value.trailing_zeros() == 2,
            concat!(stringify!($type), " trailing zeros")
        );

        let zero = $opaque(0 as $type);
        assert!(
            zero.leading_zeros() == <$type>::BITS,
            concat!(stringify!($type), " zero leading zeros")
        );
        assert!(
            zero.trailing_zeros() == <$type>::BITS,
            concat!(stringify!($type), " zero trailing zeros")
        );

        let edge_ones = $opaque((!0 as $type) ^ (1 as $type));
        assert!(
            edge_ones.leading_ones() == <$type>::BITS - 1,
            concat!(stringify!($type), " leading ones")
        );
        assert!(
            edge_ones.trailing_zeros() == 1,
            concat!(stringify!($type), " edge trailing zeros")
        );
    }};
}

fn runtime_bit_counts() {
    test_bit_counts!(opaque_i8, i8);
    test_bit_counts!(opaque_u8, u8);
    test_bit_counts!(opaque_i16, i16);
    test_bit_counts!(opaque_u16, u16);
    test_bit_counts!(opaque_i32, i32);
    test_bit_counts!(opaque_u32, u32);
    test_bit_counts!(opaque_i64, i64);
    test_bit_counts!(opaque_u64, u64);
    test_bit_counts!(opaque_i128, i128);
    test_bit_counts!(opaque_u128, u128);
}

fn runtime_float_ops() {
    let h1 = opaque_f16(10.0f16);
    let h2 = opaque_f16(3.0f16);
    assert!(h1 + h2 == 13.0f16, "f16 add");
    assert!(h1 - h2 == 7.0f16, "f16 sub");
    assert!(h1 * h2 == 30.0f16, "f16 mul");
    assert!(h1 / h2 == 10.0f16 / 3.0f16, "f16 div rounding");
    assert!(h1 % h2 == 1.0f16, "f16 remainder");
    assert!(h1.algebraic_add(h2) == h1 + h2, "f16 algebraic add");
    assert!(h1.algebraic_rem(h2) == h1 % h2, "f16 algebraic remainder");
    assert!(
        opaque_f16(48.34375f16)
            .mul_add(opaque_f16(0.000013887882f16), opaque_f16(0.12438965f16))
            .to_bits()
            == 0x3001,
        "f16 fused multiply-add rounds directly instead of through f32"
    );
    assert!(
        (-opaque_f16(2.0f16)).to_bits() == (-2.0f16).to_bits(),
        "f16 negation bits"
    );
    assert!(
        opaque_f16(f16::from_bits(0x7e55)).to_bits() == 0x7e55,
        "f16 raw bits"
    );

    let f32_nan = opaque_f32(f32::NAN);
    let f64_nan = opaque_f64(f64::NAN);
    assert!(f32_nan != f32_nan, "runtime f32 NaN");
    assert!(f64_nan != f64_nan, "runtime f64 NaN");
    assert!(!(f32_nan < 0.0) && !(f32_nan <= 0.0), "f32 NaN ordered low");
    assert!(!(f32_nan > 0.0) && !(f32_nan >= 0.0), "f32 NaN ordered high");
    assert!(!(f64_nan < 0.0) && !(f64_nan <= 0.0), "f64 NaN ordered low");
    assert!(!(f64_nan > 0.0) && !(f64_nan >= 0.0), "f64 NaN ordered high");
    assert!(
        opaque_f32(f32::INFINITY) + opaque_f32(f32::NEG_INFINITY) != 0.0,
        "runtime f32 infinity"
    );

    assert!(opaque_f16(-3.5f16).abs() == 3.5f16, "f16 abs");
    assert!(opaque_f32(-3.5).abs() == 3.5, "f32 abs");
    assert!(opaque_f64(-3.5).abs() == 3.5, "f64 abs");
    assert!(opaque_f128(-3.5f128).abs() == 3.5f128, "f128 abs");

    let algebraic_left = opaque_f64(123.0);
    let algebraic_right = opaque_f64(456.0);
    assert!(algebraic_left.algebraic_add(algebraic_right) == 579.0);
    assert!(algebraic_left.algebraic_sub(algebraic_right) == -333.0);
    assert!(algebraic_left.algebraic_mul(algebraic_right) == 56_088.0);
    assert!(algebraic_left.algebraic_div(algebraic_right) == 123.0 / 456.0);
    assert!(algebraic_left.algebraic_rem(algebraic_right) == 123.0 % 456.0);

    macro_rules! test_generic_float_intrinsics {
        ($opaque:ident, $type:ty) => {{
            assert!(
                core::intrinsics::sin($opaque(0.0 as $type)) == 0.0 as $type,
                concat!(stringify!($type), " generic sin")
            );
            assert!(
                core::intrinsics::cos($opaque(0.0 as $type)) == 1.0 as $type,
                concat!(stringify!($type), " generic cos")
            );
            assert!(
                core::intrinsics::exp($opaque(0.0 as $type)) == 1.0 as $type,
                concat!(stringify!($type), " generic exp")
            );
            assert!(
                core::intrinsics::exp2($opaque(3.0 as $type)) == 8.0 as $type,
                concat!(stringify!($type), " generic exp2")
            );
            assert!(
                core::intrinsics::log($opaque(1.0 as $type)) == 0.0 as $type,
                concat!(stringify!($type), " generic log")
            );
            assert!(
                core::intrinsics::log2($opaque(8.0 as $type)) == 3.0 as $type,
                concat!(stringify!($type), " generic log2")
            );
            assert!(
                core::intrinsics::log10($opaque(1.0 as $type)) == 0.0 as $type,
                concat!(stringify!($type), " generic log10")
            );
        }};
    }

    test_generic_float_intrinsics!(opaque_f16, f16);
    test_generic_float_intrinsics!(opaque_f32, f32);
    test_generic_float_intrinsics!(opaque_f64, f64);
    test_generic_float_intrinsics!(opaque_f128, f128);
}

fn runtime_new_integer_intrinsics() {
    assert!(
        core::intrinsics::integer_min(opaque_i32(-7), opaque_i32(4)) == -7,
        "signed integer_min"
    );
    assert!(
        core::intrinsics::integer_max(opaque_i32(-7), opaque_i32(4)) == 4,
        "signed integer_max"
    );
    assert!(
        core::intrinsics::integer_min(opaque_u64(u64::MAX), opaque_u64(3)) == 3,
        "unsigned integer_min"
    );
    assert!(
        core::intrinsics::integer_max(opaque_u64(u64::MAX), opaque_u64(3)) == u64::MAX,
        "unsigned integer_max"
    );
    assert!(
        core::intrinsics::integer_min(opaque_i128(i128::MIN), opaque_i128(17)) == i128::MIN,
        "wide signed integer_min"
    );
    assert!(
        core::intrinsics::integer_max(opaque_u128(u128::MAX), opaque_u128(17)) == u128::MAX,
        "wide unsigned integer_max"
    );

    assert!(opaque_u8(0x12).swap_bytes() == 0x12, "u8 byte swap");
    assert!(opaque_u16(0x1234).swap_bytes() == 0x3412, "u16 byte swap");
    assert!(opaque_u32(0x1234_5678).swap_bytes() == 0x7856_3412, "u32 byte swap");
    assert!(
        opaque_u64(0x0123_4567_89ab_cdef).swap_bytes() == 0xefcd_ab89_6745_2301,
        "u64 byte swap"
    );
    assert!(
        opaque_u128(0x0011_2233_4455_6677_8899_aabb_ccdd_eeff).swap_bytes()
            == 0xffee_ddcc_bbaa_9988_7766_5544_3322_1100,
        "u128 byte swap"
    );
    assert!(opaque_u8(0x81).rotate_left(1) == 0x03, "u8 rotate left");
    assert!(opaque_i16(-32_767).rotate_right(4) == 0x1800, "i16 rotate right");
    assert!(
        opaque_u32(0x0123_4567).reverse_bits() == 0xe6a2_c480,
        "u32 reverse bits"
    );
    let wide = 0x0123_4567_89ab_cdef_fedc_ba98_7654_3210_u128;
    assert!(
        opaque_u128(wide).rotate_left(68) == wide.rotate_left(68),
        "u128 rotate left"
    );
    let signed_wide = -0x0123_4567_89ab_cdef_i128;
    assert!(
        opaque_i128(signed_wide).reverse_bits() == signed_wide.reverse_bits(),
        "i128 reverse bits"
    );
    let one_at_100 = opaque_u128(1_u128 << 100);
    assert!(one_at_100.highest_one() == Some(100), "u128 highest one");
    assert!(one_at_100.lowest_one() == Some(100), "u128 lowest one");
    assert!(
        core::num::NonZeroU128::new(one_at_100)
            .is_some_and(|value| value.highest_one() == 100 && value.lowest_one() == 100),
        "u128 nonzero niche materialization"
    );
    assert!(
        format!("{} {:x}", opaque_i128(-123_456_789), opaque_u128(0xfeed_beef))
            == "-123456789 feedbeef",
        "128-bit formatting function pointers"
    );

    let signed_i8 = (-100_i8).carrying_mul_add(-2, 100, 100);
    assert!(
        opaque_i8(-100).carrying_mul_add(opaque_i8(-2), opaque_i8(100), opaque_i8(100))
            == signed_i8,
        "i8 signed carrying multiply-add"
    );
    let signed_i32 = 1_000_000_000_i32.carrying_mul_add(-10, 10, 10);
    assert!(
        opaque_i32(1_000_000_000).carrying_mul_add(
            opaque_i32(-10),
            opaque_i32(10),
            opaque_i32(10),
        ) == signed_i32,
        "i32 signed carrying multiply-add"
    );
    let signed_i128 = i128::MIN.carrying_mul_add(-3, i128::MAX, 7);
    assert!(
        opaque_i128(i128::MIN).carrying_mul_add(
            opaque_i128(-3),
            opaque_i128(i128::MAX),
            opaque_i128(7),
        ) == signed_i128,
        "i128 signed carrying multiply-add"
    );

    assert!(unsafe { opaque_u32(1).unchecked_disjoint_bitor(4) } == 5);
    assert!(unsafe { core::intrinsics::disjoint_bitor(false, true) });
    assert!(opaque_u8(0b1000_0001).funnel_shl(0b0011_0001, 4) == 0b0001_0011);
    assert!(opaque_u16(0x1234).funnel_shr(0xabcd, 8) == 0x34ab);
    assert!(opaque_u16(0x00ef).carryless_mul(0x0080) == 0x7780);
    assert!(opaque_u32(0x0123_4567).carryless_mul(1 << 16) == 0x4567_0000);
    assert!(
        opaque_u64(0x0123_4567_89ab_cdef).carryless_mul(1 << 32)
            == 0x89ab_cdef_0000_0000
    );
    assert!(
        opaque_u128(0x0123_4567_89ab_cdef).carryless_mul(1 << 64)
            == 0x0123_4567_89ab_cdef_0000_0000_0000_0000
    );
    assert!(opaque_u8(0xaa).carryless_mul(0x55) == 0x22);
}

fn runtime_casts() {
    assert!(opaque_i8(-1) as u8 == u8::MAX, "i8 to u8");
    assert!(opaque_u8(u8::MAX) as i8 == -1, "u8 to i8");
    assert!(opaque_u8(u8::MAX) as u16 == 255, "u8 to u16 zero extension");
    assert!(opaque_u8(u8::MAX) as i16 == 255, "u8 to i16 zero extension");
    assert!(opaque_u8(u8::MAX) as u32 == 255, "u8 to u32 zero extension");
    assert!(opaque_u8(u8::MAX) as i32 == 255, "u8 to i32 zero extension");
    assert!(
        opaque_i16(-1) as u64 == u64::MAX,
        "i16 to u64 sign extension"
    );
    assert!(
        opaque_u16(u16::MAX) as u64 == 65_535,
        "u16 to u64 zero extension"
    );
    assert!(
        opaque_u32(u32::MAX) as u64 == 4_294_967_295,
        "u32 to u64 zero extension"
    );
    assert!(
        opaque_u64(u64::MAX) as u32 == u32::MAX,
        "u64 to u32 truncation"
    );
    assert!(
        opaque_i64(-1) as u128 == u128::MAX,
        "i64 to u128 sign extension"
    );
    assert!(
        opaque_u64(u64::MAX) as u128 == u64::MAX as u128,
        "u64 to u128 zero extension"
    );
    assert!(opaque_i64(-1) as i128 == -1, "i64 to i128 sign extension");
    assert!(
        opaque_u64(u64::MAX) as i128 == u64::MAX as i128,
        "u64 to i128 zero extension"
    );
    assert!(opaque_i128(-1) as u128 == u128::MAX, "i128 to u128 bits");
    assert!(opaque_u128(u128::MAX) as i128 == -1, "u128 to i128 bits");
    assert!(
        opaque_u128((1u128 << 100) + 7) as u64 == 7,
        "u128 to u64 truncation"
    );

    assert!(opaque_u16(255).isqrt() == 15, "u16 isqrt below u8 boundary");
    assert!(opaque_u16(256).isqrt() == 16, "u16 isqrt above u8 boundary");

    assert!(opaque_u32(u32::MAX) as f64 == 4_294_967_295.0, "u32 to f64");
    assert!(opaque_u64(u64::MAX) as f64 == u64::MAX as f64, "u64 to f64");
    for (midpoint, lower_bits) in [
        ((1u64 << 62) + (1 << 38), 0x5e80_0000),
        ((1u64 << 63) + (1 << 39), 0x5f00_0000),
    ] {
        assert_eq!((opaque_u64(midpoint) as f32).to_bits(), lower_bits);
        assert_eq!(
            (opaque_u64(midpoint + 1) as f32).to_bits(),
            lower_bits + 1,
            "u64 to f32 rounds above the midpoint"
        );
    }
    let midpoint = (1u64 << 63) + (1 << 10);
    assert_eq!(
        (opaque_u64(midpoint) as f64).to_bits(),
        0x43e0_0000_0000_0000
    );
    assert_eq!(
        (opaque_u64(midpoint + 1) as f64).to_bits(),
        0x43e0_0000_0000_0001,
        "u64 to f64 rounds above the midpoint"
    );
    assert!(
        opaque_i128(-(1i128 << 100)) as f64 == -(1i128 << 100) as f64,
        "i128 to f64"
    );
    assert!(
        opaque_u128(1u128 << 127) as f64 == (1u128 << 127) as f64,
        "u128 to f64"
    );

    assert!(opaque_f64(f64::NAN) as i32 == 0, "NaN to i32");
    assert!(
        opaque_f64(f64::INFINITY) as i16 == i16::MAX,
        "infinity to i16 saturates"
    );
    assert!(
        opaque_f64(-1.0) as u64 == 0,
        "negative float to u64 saturates"
    );
    assert!(
        opaque_f64(18_446_744_073_709_551_616.0) as u64 == u64::MAX,
        "large float to u64 saturates"
    );
    assert!(
        opaque_f64(170_141_183_460_469_231_731_687_303_715_884_105_728.0) as i128 == i128::MAX,
        "large float to i128 saturates"
    );
    assert!(
        opaque_f64(-170_141_183_460_469_231_731_687_303_715_884_105_728.0) as i128 == i128::MIN,
        "small float to i128 saturates"
    );
    assert!(
        opaque_f64(340_282_366_920_938_463_463_374_607_431_768_211_456.0) as u128 == u128::MAX,
        "large float to u128 saturates"
    );
    assert!(
        opaque_f64(-10.0) as u128 == 0,
        "negative float to u128 saturates"
    );

    assert!(opaque_f32(1.5) as f16 == 1.5f16, "f32 to f16");
    assert!(opaque_f64(1.5) as f16 == 1.5f16, "f64 to f16");
    assert!(opaque_i16(2_046) as f16 == 2_046.0f16, "i16 to f16");
    assert!(opaque_i16(-2_048) as f16 == -2_048.0f16, "negative i16 to f16");
    assert!(opaque_f16(2_046.0f16) as i16 == 2_046, "f16 to i16");
    assert!(opaque_f16(1.5f16) as f32 == 1.5, "f16 to f32");
    assert!(opaque_f16(65_504.0f16) as u32 == 65_504, "f16 to u32");

    assert!(
        opaque_i128(-(1i128 << 100)) as f128 == -(1i128 << 100) as f128,
        "i128 to f128"
    );
    assert!(
        opaque_u128(u128::MAX) as f128 == u128::MAX as f128,
        "u128 to f128"
    );
    assert!(
        opaque_f64(1.25) as f128 == 1.25f128,
        "f64 to f128 exact widening"
    );
    assert!(
        opaque_f128(123.75f128) as i128 == 123,
        "f128 to i128 truncation"
    );
    assert!(
        opaque_f128(-1.0f128) as u128 == 0,
        "negative f128 to u128 saturates"
    );
    assert!(opaque_f128(1.5f128) as f64 == 1.5, "f128 to f64");
    assert!(opaque_f128(1.5f128) as f16 == 1.5f16, "f128 to f16");
    let half_midpoint_bits = (0x3fffu128 << 112) | (1u128 << 101);
    let half_midpoint = opaque_f128(f128::from_bits(opaque_u128(half_midpoint_bits)));
    let above_half_midpoint = opaque_f128(f128::from_bits(opaque_u128(half_midpoint_bits + 1)));
    assert!(half_midpoint as f16 == 1.0f16, "f128 to f16 ties to even");
    assert!(
        (above_half_midpoint as f16).to_bits() == 0x3c01,
        "f128 to f16 rounds above midpoint"
    );
}

fn runtime_float_to_int_unchecked() {
    macro_rules! assert_casts {
        ($value:expr, $($target:ty),+ $(,)?) => {{
            let value = $value;
            $(
                let converted = unsafe {
                    core::intrinsics::float_to_int_unchecked::<_, $target>(value)
                };
                assert!(converted == 123 as $target);
            )+
        }};
    }

    assert_casts!(
        opaque_f16(123.75_f16),
        u8,
        u16,
        u32,
        u64,
        u128,
        usize,
        i8,
        i16,
        i32,
        i64,
        i128,
        isize,
    );
    assert_casts!(
        opaque_f32(123.75_f32),
        u8,
        u16,
        u32,
        u64,
        u128,
        usize,
        i8,
        i16,
        i32,
        i64,
        i128,
        isize,
    );
    assert_casts!(
        opaque_f64(123.75_f64),
        u8,
        u16,
        u32,
        u64,
        u128,
        usize,
        i8,
        i16,
        i32,
        i64,
        i128,
        isize,
    );
    assert_casts!(
        opaque_f128(123.75_f128),
        u8,
        u16,
        u32,
        u64,
        u128,
        usize,
        i8,
        i16,
        i32,
        i64,
        i128,
        isize,
    );

    assert!(unsafe { f64::to_int_unchecked::<i8>(opaque_f64(-123.75)) } == -123);
    assert!(unsafe { f128::to_int_unchecked::<i128>(opaque_f128(-123.75_f128)) } == -123);
}

fn runtime_i64_isqrt_extended() {
    let check = |n: i64, expected: i64| {
        let n = opaque_i64(n);
        assert!(n.isqrt() == expected);
        assert!(n.checked_isqrt() == Some(expected));
    };

    let mut n = 0_i64;
    for sqrt_n in 0..1_024_i64 {
        check(n, sqrt_n);
        n += sqrt_n;
        check(n, sqrt_n);
        n += sqrt_n;
        check(n, sqrt_n);
        n += 1;
    }

    let maximum_sqrt = i64::MAX.isqrt();
    let mut n = maximum_sqrt * maximum_sqrt;
    for sqrt_n in (maximum_sqrt - 1_024..maximum_sqrt).rev() {
        check(n, sqrt_n + 1);
        n -= 1;
        check(n, sqrt_n);
        n -= sqrt_n;
        check(n, sqrt_n);
        n -= sqrt_n;
    }

    assert!(opaque_i64(-1).checked_isqrt().is_none());
    assert!(opaque_i64(i64::MIN).checked_isqrt().is_none());
}

fn runtime_pointer_width() {
    type Huge = [u8; 0x8000_0000];
    const HIGH_ADDRESS: usize = 0x1_0000_0000;
    const HUGE_POINTER: *const Huge = core::ptr::without_provenance(HIGH_ADDRESS);

    assert!(core::mem::size_of::<usize>() == 8, "usize is 64-bit");
    assert!(core::mem::size_of::<isize>() == 8, "isize is 64-bit");
    assert!(
        core::mem::size_of::<[u8; 0x8000_0000]>() == 0x8000_0000usize,
        "size_of returns the full 64-bit usize value"
    );
    assert!(
        core::mem::align_of::<[u8; 0x8000_0000]>() == 1usize,
        "align_of returns usize"
    );
    let huge_pointee = core::ptr::without_provenance::<Huge>(HIGH_ADDRESS);
    assert!(
        huge_pointee.addr() == HIGH_ADDRESS,
        "provenance-free pointers retain 64-bit addresses and pointee layouts"
    );
    assert!(
        HUGE_POINTER.addr() == HIGH_ADDRESS,
        "constant pointers retain 64-bit pointee layouts"
    );
    assert!(
        core::ptr::null::<Huge>().addr() == 0,
        "null pointers accept 64-bit pointee layouts"
    );
    assert!(
        core::ptr::dangling::<Huge>().addr() == 1,
        "dangling pointers accept 64-bit pointee layouts"
    );
    let cast = core::ptr::without_provenance::<u8>(HIGH_ADDRESS).cast::<Huge>();
    assert!(
        cast.addr() == HIGH_ADDRESS,
        "pointer casts retain 64-bit pointee layouts"
    );

    #[repr(C)]
    struct HugeFieldOffset {
        prefix: Huge,
        tail: u8,
    }
    let base = core::ptr::without_provenance::<HugeFieldOffset>(HIGH_ADDRESS);
    let tail = unsafe { core::ptr::addr_of!((*base).tail) };
    assert!(
        tail.addr() == HIGH_ADDRESS + 0x8000_0000,
        "struct field projection preserves 64-bit byte offsets"
    );
    let value = 123u32;
    let address = (&value as *const u32) as usize;
    assert!(
        address > u32::MAX as usize,
        "pointer address preserves high 32 bits"
    );
    assert!(
        (address as u64) > u32::MAX as u64,
        "pointer to u64 preserves high bits"
    );
}

#[inline(never)]
fn add_refs(x: &i32, y: &i32) -> i32 {
    x + y
}

macro_rules! assert_forwarded_ref_binop {
    ($left:expr, $right:expr, $op:tt, $expected:expr, $name:literal) => {
        assert!(
            ($left) $op &($right) == $expected,
            concat!($name, ": value op &value")
        );
        assert!(
            &($left) $op ($right) == $expected,
            concat!($name, ": &value op value")
        );
        assert!(
            &($left) $op &($right) == $expected,
            concat!($name, ": &value op &value")
        );
    };
}

fn forwarded_reference_ops() {
    let a = opaque_i32(20);
    let b = opaque_i32(5);

    // Keep the original regression behind a function boundary so the operands
    // remain JVM pointers and cannot be folded into an owned-value operation.
    assert!(add_refs(&a, &b) == 25, "add_refs(&i32, &i32)");

    // core forwards all three owned/reference combinations for primitive
    // binary operators. Exercise every forwarded integer operator here.
    assert_forwarded_ref_binop!(a, b, +, 25, "reference add");
    assert_forwarded_ref_binop!(a, b, -, 15, "reference sub");
    assert_forwarded_ref_binop!(a, b, *, 100, "reference mul");
    assert_forwarded_ref_binop!(a, b, /, 4, "reference div");
    assert_forwarded_ref_binop!(a, b, %, 0, "reference rem");
    assert_forwarded_ref_binop!(a, b, &, 4, "reference bitand");
    assert_forwarded_ref_binop!(a, b, |, 21, "reference bitor");
    assert_forwarded_ref_binop!(a, b, ^, 17, "reference bitxor");

    let shift = opaque_u32(2);
    assert_forwarded_ref_binop!(a, shift, <<, 80, "reference shl");
    assert_forwarded_ref_binop!(a, shift, >>, 5, "reference shr");
    assert!(-&a == -20, "reference neg");
    assert!(!&a == !20, "reference not");

    // Assignment operators have a separate core forwarding macro: T op= &T.
    let mut assigned = opaque_i32(20);
    assigned += &b;
    assert!(assigned == 25, "reference add_assign");
    assigned -= &b;
    assert!(assigned == 20, "reference sub_assign");
    assigned *= &b;
    assert!(assigned == 100, "reference mul_assign");
    assigned /= &b;
    assert!(assigned == 20, "reference div_assign");
    assigned %= &b;
    assert!(assigned == 0, "reference rem_assign");

    assigned = opaque_i32(20);
    assigned &= &b;
    assert!(assigned == 4, "reference bitand_assign");
    assigned |= &b;
    assert!(assigned == 5, "reference bitor_assign");
    assigned ^= &b;
    assert!(assigned == 0, "reference bitxor_assign");
    assigned = opaque_i32(20);
    assigned <<= &shift;
    assert!(assigned == 80, "reference shl_assign");
    assigned >>= &shift;
    assert!(assigned == 20, "reference shr_assign");

    // Cover the other JVM value representations used by primitive operators.
    let wide_a = opaque_i128(1_i128 << 100);
    let wide_b = opaque_i128(7);
    assert!(
        &wide_a + &wide_b == (1_i128 << 100) + 7,
        "i128 reference add"
    );

    let float_a = opaque_f64(10.0);
    let float_b = opaque_f64(4.0);
    assert_forwarded_ref_binop!(float_a, float_b, +, 14.0, "f64 reference add");
    assert_forwarded_ref_binop!(float_a, float_b, -, 6.0, "f64 reference sub");
    assert_forwarded_ref_binop!(float_a, float_b, *, 40.0, "f64 reference mul");
    assert_forwarded_ref_binop!(float_a, float_b, /, 2.5, "f64 reference div");
    assert_forwarded_ref_binop!(float_a, float_b, %, 2.0, "f64 reference rem");
    assert!(-&float_a == -10.0, "f64 reference neg");

    let quad_a = opaque_f128(10.0f128);
    let quad_b = opaque_f128(4.0f128);
    assert!(&quad_a + &quad_b == 14.0f128, "f128 reference add");

    // Reference comparisons compare pointees, not JVM pointer identity.
    let same_as_a = opaque_i32(20);
    assert!(&a == &same_as_a, "reference value equality");
    assert!(
        !core::ptr::eq(&a, &same_as_a),
        "distinct reference identity"
    );
    assert!(&a != &b, "reference inequality");
    assert!(&b < &a, "reference less than");
    assert!(&b <= &a, "reference less than or equal");
    assert!(&a > &b, "reference greater than");
    assert!(&a >= &b, "reference greater than or equal");
}

macro_rules! assert_f128_bits {
    ($value:expr, $expected:expr, $message:literal $(,)?) => {
        assert!($value.to_bits() == $expected, $message);
    };
}

fn pass_through<T>(v: T) -> T {
    v
}

fn as_f64(v: u128) -> f64 {
    v as f64
}

fn as_f32(v: u128) -> f32 {
    v as f32
}

fn ratio(a: u128, b: u128) -> f64 {
    // Mirrors the num_bigint nth_root shape: two big-int derived doubles
    // combined with float arithmetic.
    a as f64 / b as f64
}

#[inline(never)]
fn read(pointer: *const i32) -> i32 {
    unsafe { *pointer + 1 }
}

struct ArrayBackedValue {
    prefix: u32,
    values: [u32; 40],
}

impl Clone for ArrayBackedValue {
    fn clone(&self) -> Self {
        Self {
            prefix: self.prefix,
            values: self.values,
        }
    }
}

impl core::clone::UseCloned for ArrayBackedValue {}

fn copied_arrays_are_independent() {
    let original = ArrayBackedValue {
        prefix: 7,
        values: [11; 40],
    };
    let mut cloned = original.clone();
    cloned.values[0] = 99;
    cloned.values[39] = 101;
    assert!(original.prefix == 7 && cloned.prefix == 7);
    assert!(original.values[0] == 11 && original.values[39] == 11);
    assert!(cloned.values[0] == 99 && cloned.values[39] == 101);
}

fn dereferenced_array_references_are_values() {
    let mut bytes = *b"Hello, World!";
    bytes.copy_within(..3, 10);
    assert!(&bytes == b"Hello, WorHel");

    let original = [1_u32, 2, 3, 4];
    let mut copied = *&original;
    copied[0] = 99;
    assert!(original == [1, 2, 3, 4]);
    assert!(copied == [99, 2, 3, 4]);
}

const fn const_write_bytes_preserves_unwritten_elements() {
    const ZEROED_PREFIX: [u32; 3] = {
        let mut values = [1, 2, 3];
        unsafe { core::intrinsics::write_bytes(values.as_mut_ptr(), 0, 2) };
        values
    };
    const FILLED_PREFIX: [u32; 3] = {
        let mut values = [1, 2, 3];
        unsafe { core::intrinsics::write_bytes(values.as_mut_ptr(), 1, 2) };
        values
    };

    assert!(ZEROED_PREFIX[0] == 0);
    assert!(ZEROED_PREFIX[1] == 0);
    assert!(ZEROED_PREFIX[2] == 3);
    assert!(FILLED_PREFIX[0] == 0x0101_0101);
    assert!(FILLED_PREFIX[1] == 0x0101_0101);
    assert!(FILLED_PREFIX[2] == 3);
}

fn test_try_branch_zst_residual() {
    use core::num::NonZero;
    use core::ops::ControlFlow::{Break, Continue};
    use core::ops::Try;

    let one = NonZero::new(1_u32).unwrap();
    assert!(Ok::<(), NonZero<u32>>(()).branch() == Continue(()));
    assert!(Err::<(), NonZero<u32>>(one).branch() == Break(Err(one)));
    assert!(Ok::<NonZero<u32>, ()>(one).branch() == Continue(one));
    assert!(Err::<NonZero<u32>, ()>(()).branch() == Break(Err(())));
}

fn main() {
    assert!(!runtime_needs_drop::<u64>());
    assert!(!runtime_needs_drop::<*mut String>());
    assert!(runtime_needs_drop::<String>());
    assert!(runtime_needs_drop::<Option<String>>());

    large_constant_value_semantics();
    test_try_branch_zst_residual();
    fixed_array_pattern_checks_every_element();
    runtime_integer_ops();
    runtime_division_intrinsics();
    runtime_bit_counts();
    runtime_float_ops();
    runtime_new_integer_intrinsics();
    runtime_casts();
    runtime_float_to_int_unchecked();
    runtime_i64_isqrt_extended();
    runtime_pointer_width();
    forwarded_reference_ops();
    copied_arrays_are_independent();
    dereferenced_array_references_are_values();
    const_write_bytes_preserves_unwritten_elements();

    assert!(sparse_switch(-1000) == 10, "sparse switch negative case");
    assert!(sparse_switch(0) == 20, "sparse switch zero case");
    assert!(sparse_switch(1000) == 30, "sparse switch positive case");
    assert!(sparse_switch(7) == 40, "sparse switch default case");

    // u8 comparisons
    test_comparisons!(u8, 5u8, 5u8, 10u8, 2u8, 0u8, 0u8);

    // i8 comparisons
    test_comparisons!(i8, 5i8, 5i8, 10i8, -2i8, 0i8, 0i8);

    // u16 comparisons
    test_comparisons!(u16, 5u16, 5u16, 10u16, 2u16, 0u16, 0u16);

    // i16 comparisons
    test_comparisons!(i16, 5i16, 5i16, 10i16, -2i16, 0i16, 0i16);

    // f16 comparisons
    test_comparisons_float!(
        f16,
        5.0f16,
        5.0f16,
        10.5f16,
        -2.1f16,
        0.0f16,
        -0.0f16,
        f16::NAN
    );

    // u32 comparisons
    test_comparisons!(u32, 5u32, 5u32, 10u32, 2u32, 0u32, 0u32);

    // i32 comparisons
    test_comparisons!(i32, 5i32, 5i32, 10i32, -2i32, 0i32, 0i32);

    // f32 comparisons
    test_comparisons_float!(
        f32,
        5.0f32,
        5.0f32,
        10.5f32,
        -2.1f32,
        0.0f32,
        -0.0f32,
        f32::NAN
    );

    // i64 comparisons
    test_comparisons!(i64, 500i64, 500i64, 1000i64, -200i64, 0i64, 0i64);

    // f64 comparisons
    test_comparisons_float!(
        f64,
        5.0f64,
        5.0f64,
        10.5f64,
        -2.1f64,
        0.0f64,
        -0.0f64,
        f64::NAN
    );

    // u128 comparisons
    test_comparisons!(
        u128,
        5_000_000_000_000_000_000_000u128,
        5_000_000_000_000_000_000_000u128,
        10_000_000_000_000_000_000_000u128,
        2u128,
        0u128,
        0u128
    );

    // i128 comparisons
    test_comparisons!(
        i128,
        5_000_000_000_000_000_000_000i128,
        5_000_000_000_000_000_000_000i128,
        10_000_000_000_000_000_000_000i128,
        -2i128,
        0i128,
        0i128
    );

    // f128 comparisons
    test_comparisons_float!(
        f128,
        opaque_f128(5.0f128),
        opaque_f128(5.0f128),
        opaque_f128(10.5f128),
        opaque_f128(-2.1f128),
        opaque_f128(0.0f128),
        opaque_f128(-0.0f128),
        opaque_f128(f128::NAN)
    );

    // u8 binary operations
    test_binary_ops!(
        u8,
        0b1100_1010u8,
        0b1010_0110u8,
        0u8,
        0b1000_0010u8,
        0b1110_1110u8,
        0b0110_1100u8
    );

    // i8 binary operations
    test_binary_ops!(
        i8, -54i8, // 0b11001010
        -90i8, // 0b10100110
        0i8, -126i8, // a & b = 0b10000010
        -18i8,  // a | b = 0b11101110
        108i8   // a ^ b = 0b01101100
    );

    // u16 binary operations
    test_binary_ops!(
        u16, 0xACF0u16, // 1010110011110000
        0x5A0Fu16, // 0101101000001111
        0u16, 0x0800u16, // a & b
        0xFEFFu16, // a | b
        0xF6FFu16  // a ^ b
    );

    // i16 binary operations
    test_binary_ops!(
        i16, -21264i16, // 0xACF0
        23055i16,  // 0x5A0F
        0i16, 2048i16,  // a & b = 0x0800
        -257i16,  // a | b = 0xFEFF
        -2305i16  // a ^ b = 0xF6FF
    );

    // u32 binary operations
    test_binary_ops!(
        u32,
        0xDEADBEEFu32,
        0xFEEDC0DEu32,
        0u32,
        0xDEAD80CEu32, // a & b
        0xFEEDFEFFu32, // a | b
        0x20407E31u32  // a ^ b
    );

    // i32 binary operations
    test_binary_ops!(
        i32,
        0b1100_1010i32,
        0b1010_0110i32,
        0i32,
        0b1000_0010i32,
        0b1110_1110i32,
        0b0110_1100i32
    );

    // u64 binary operations
    test_binary_ops!(
        u64,
        0x1234_5678_9ABC_DEF0u64,
        0x0FED_CBA9_8765_4321u64,
        0u64,
        0x0224_4228_8224_4220u64,
        0x1FFD_DFF9_9FFD_DFF1u64,
        0x1DD9_9DD1_1DD9_9DD1u64
    );

    // i64 binary operations
    test_binary_ops!(
        i64,
        0x1234_5678_9ABC_DEF0i64,
        0x0FED_CBA9_8765_4321i64,
        0i64,
        0x0224_4228_8224_4220i64,
        0x1FFD_DFF9_9FFD_DFF1i64,
        0x1DD9_9DD1_1DD9_9DD1i64
    );

    // u128 binary operations
    test_binary_ops!(
        u128,
        0x1234_5678_9ABC_DEF0_1234_5678_9ABC_DEF0u128,
        0x0FED_CBA9_8765_4321_0FED_CBA9_8765_4321u128,
        0u128,
        0x0224_4228_8224_4220_0224_4228_8224_4220u128,
        0x1FFD_DFF9_9FFD_DFF1_1FFD_DFF9_9FFD_DFF1u128,
        0x1DD9_9DD1_1DD9_9DD1_1DD9_9DD1_1DD9_9DD1u128
    );

    // i128 binary operations
    test_binary_ops!(
        i128,
        0x1234_5678_9ABC_DEF0_1234_5678_9ABC_DEF0i128,
        0x0FED_CBA9_8765_4321_0FED_CBA9_8765_4321i128,
        0i128,
        0x0224_4228_8224_4220_0224_4228_8224_4220i128,
        0x1FFD_DFF9_9FFD_DFF1_1FFD_DFF9_9FFD_DFF1i128,
        0x1DD9_9DD1_1DD9_9DD1_1DD9_9DD1_1DD9_9DD1i128
    );

    // u8 operations
    test_ops!(u8, 10u8, 5u8, 0u8, 15u8, 5u8, 50u8, 2u8);

    // i8 operations
    test_ops!(i8, 10i8, 5i8, 0i8, 15i8, 5i8, 50i8, 2i8);

    // u16 operations
    test_ops!(u16, 10u16, 5u16, 0u16, 15u16, 5u16, 50u16, 2u16);

    // i16 operations
    test_ops!(i16, 10i16, 5i16, 0i16, 15i16, 5i16, 50i16, 2i16);

    // f16 operations
    test_ops!(
        f16, 10.0f16, 2.0f16, 0.0f16, 12.0f16, 8.0f16, 20.0f16, 5.0f16
    );

    // u32 operations
    test_ops!(
        u32,
        10000u32,
        5000u32,
        0u32,
        15000u32,
        5000u32,
        50000000u32,
        2u32
    );

    // i32 operations
    test_ops!(
        i32,
        10000i32,
        5000i32,
        0i32,
        15000i32,
        5000i32,
        50000000i32,
        2i32
    );

    // f32 operations
    test_ops!(
        f32, 10.5f32, 2.5f32, 0.0f32, 13.0f32, 8.0f32, 26.25f32, 4.2f32
    );

    // u64 operations
    test_ops!(
        u64,
        1000000u64,
        200000u64,
        0u64,
        1200000u64,
        800000u64,
        200000000000u64,
        5u64
    );

    // i64 operations
    test_ops!(
        i64,
        1000000i64,
        200000i64,
        0i64,
        1200000i64,
        800000i64,
        200000000000i64,
        5i64
    );

    // f64 operations
    test_ops!(
        f64, 10.5f64, 2.5f64, 0.0f64, 13.0f64, 8.0f64, 26.25f64, 4.2f64
    );

    // u128 operations
    test_ops!(
        u128,
        1000000000000000000u128,
        200000000000000000u128,
        0u128,
        1200000000000000000u128,
        800000000000000000u128,
        200000000000000000000000000000000000u128,
        5u128
    );

    // i128 operations
    test_ops!(
        i128,
        1000000000000000000i128,
        200000000000000000i128,
        0i128,
        1200000000000000000i128,
        800000000000000000i128,
        200000000000000000000000000000000000i128,
        5i128
    );

    // f128 operations
    test_ops!(
        f128,
        opaque_f128(10.0f128),
        opaque_f128(2.0f128),
        opaque_f128(0.0f128),
        12.0f128,
        8.0f128,
        20.0f128,
        5.0f128
    );

    const F128_SIGN: u128 = 1u128 << 127;
    const F128_ONE: u128 = 0x3fff_0000_0000_0000_0000_0000_0000_0000;
    const F128_INFINITY: u128 = 0x7fff_0000_0000_0000_0000_0000_0000_0000;
    const F128_MAX: u128 = 0x7ffe_ffff_ffff_ffff_ffff_ffff_ffff_ffff;
    const F128_NAN_PAYLOAD: u128 = 0x7fff_8000_0000_0000_0000_0000_0000_1234;

    // Every category of binary128 value must survive a JVM round trip bit-for-bit.
    assert_f128_bits!(
        opaque_f128(f128::from_bits(0)),
        0,
        "f128 positive zero bits"
    );
    assert_f128_bits!(
        opaque_f128(f128::from_bits(F128_SIGN)),
        F128_SIGN,
        "f128 negative zero bits",
    );
    assert_f128_bits!(
        opaque_f128(f128::from_bits(1)),
        1,
        "f128 smallest subnormal bits",
    );
    assert_f128_bits!(
        opaque_f128(f128::from_bits(F128_INFINITY)),
        F128_INFINITY,
        "f128 infinity bits",
    );
    assert_f128_bits!(
        opaque_f128(f128::from_bits(F128_NAN_PAYLOAD)),
        F128_NAN_PAYLOAD,
        "f128 NaN payload bits",
    );

    let one = opaque_f128(f128::from_bits(F128_ONE));
    let epsilon = opaque_f128(f128::EPSILON);
    assert_f128_bits!(one + epsilon, F128_ONE + 1, "f128 retains full precision");
    assert_f128_bits!(
        opaque_f128(f128::from_bits(1)) + opaque_f128(f128::from_bits(1)),
        2,
        "f128 subnormal addition",
    );
    assert_f128_bits!(
        opaque_f128(f128::from_bits(F128_MAX)) + opaque_f128(f128::from_bits(F128_MAX)),
        F128_INFINITY,
        "f128 overflow to infinity",
    );
    assert_f128_bits!(
        opaque_f128(1.0f128) / opaque_f128(10.0f128),
        0x3ffb_9999_9999_9999_9999_9999_9999_999a,
        "f128 division rounds to nearest even",
    );
    assert!(
        opaque_f128(6.0f128) / opaque_f128(-2.0f128) == -3.0f128,
        "f128 division sign",
    );
    assert!(5.5f128 % 2.0f128 == 1.5f128, "f128 remainder semantics");

    let positive_nan = opaque_f128(f128::from_bits(F128_NAN_PAYLOAD));
    assert_f128_bits!(
        -positive_nan,
        F128_NAN_PAYLOAD ^ F128_SIGN,
        "f128 negation bits"
    );
    let invalid = opaque_f128(f128::INFINITY) + opaque_f128(f128::NEG_INFINITY);
    assert!(
        invalid != invalid,
        "f128 infinity plus negative infinity is NaN"
    );
    let zero_over_zero = opaque_f128(0.0f128) / opaque_f128(0.0f128);
    assert!(
        zero_over_zero != zero_over_zero,
        "f128 zero divided by zero is NaN"
    );

    // Credit for tests from this point on: AnuthaDev
    // Widening casts out of 128-bit integer types.
    let big: u128 = 1_000_000;
    assert!(big as f64 == 1_000_000.0);
    assert!(big as f32 == 1_000_000.0f32);
    assert!(as_f64(big) == 1_000_000.0);
    assert!(as_f32(big) == 1_000_000.0f32);

    let signed: i128 = -250;
    assert!(signed as f64 == -250.0);
    assert!(signed as f32 == -250.0f32);

    // Through a generic call boundary, then converted.
    let hopped = pass_through(big);
    assert!(hopped as f64 == 1_000_000.0);
    let hopped_f = pass_through(big as f64);
    assert!(hopped_f == 1_000_000.0);

    // Float arithmetic on big-int derived values.
    assert!(ratio(84, 2) == 42.0);
    let user_read_value = 41;
    assert!(read(&user_read_value) == 42, "user function named read");
    let x: u128 = 7;
    let y = x as f64 * 6.0;
    assert!(y == 42.0);

    // Back into 128-bit integer types.
    let back = 42.9_f64 as u128;
    assert!(back == 42);
    let back_signed = -42.9_f64 as i128;
    assert!(back_signed == -42);

    // Integer accessor paths must keep working alongside the float ones.
    assert!(big as u64 == 1_000_000);
    assert!(big as u32 == 1_000_000);
    assert!(big as i64 == 1_000_000);
    assert!((signed as i32) == -250);

    // Round trips.
    let round: u128 = (big as f64) as u128;
    assert!(round == 1_000_000);
    let small: u128 = 3;
    assert!(small as f32 as u128 == 3);

    let x: i32 = opaque_i32(42);
    let y: f64 = x as f64;
    assert!(y == 42.0, "i32 -> f64: expected 42.0, got {}", y);

    let x: i32 = opaque_i32(-100);
    let y: f64 = x as f64;
    assert!(
        y == -100.0,
        "i32 -> f64 negative: expected -100.0, got {}",
        y
    );

    let x: i32 = opaque_i32(i32::MAX);
    let y: f64 = x as f64;
    assert!(
        y == 2147483647.0,
        "i32 -> f64 max: expected 2147483647.0, got {}",
        y
    );

    let x: i32 = opaque_i32(i32::MIN);
    let y: f64 = x as f64;
    assert!(
        y == -2147483648.0,
        "i32 -> f64 min: expected -2147483648.0, got {}",
        y
    );

    let x: i32 = opaque_i32(42);
    let y: f32 = x as f32;
    assert!(y == 42.0, "i32 -> f32: expected 42.0, got {}", y);

    let x: u32 = opaque_u32(42);
    let y: f64 = x as f64;
    assert!(y == 42.0, "u32 -> f64: expected 42.0, got {}", y);

    let x: i64 = opaque_i64(42);
    let y: f64 = x as f64;
    assert!(y == 42.0, "i64 -> f64: expected 42.0, got {}", y);

    let x: f64 = opaque_f64(42.0);
    let y: i32 = x as i32;
    assert!(y == 42, "f64 -> i32: expected 42, got {}", y);

    const C: i32 = 42;
    const CF: f64 = C as f64;
    assert!(CF == 42.0, "const i32 -> f64: expected 42.0, got {}", CF);

    const C2: i32 = -100;
    const CF2: f64 = C2 as f64;
    assert!(
        CF2 == -100.0,
        "const i32 -> f64 negative: expected -100.0, got {}",
        CF2
    );

    const C3: i32 = i32::MAX;
    const CF3: f64 = C3 as f64;
    assert!(
        CF3 == 2147483647.0,
        "const i32 -> f64 max: expected 2147483647.0, got {}",
        CF3
    );

    const C4: i32 = i32::MIN;
    const CF4: f64 = C4 as f64;
    assert!(
        CF4 == -2147483648.0,
        "const i32 -> f64 min: expected -2147483648.0, got {}",
        CF4
    );
}
