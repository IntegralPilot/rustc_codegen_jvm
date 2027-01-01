//! Code paths that reach the parts of the runtime Android lacks: per-class
//! caches (pointers, copies) and function pointers.
use std::hint::black_box;

#[derive(Clone, Copy)]
pub struct Point {
    x: i32,
    y: i32,
}

#[repr(C)]
union Word {
    parts: [u16; 2],
    whole: u32,
}

fn double(value: i32) -> i32 {
    value * 2
}

fn add(target: &mut i32, value: i32) {
    *target += value;
}

pub fn run() -> i32 {
    let mut sum = 0;
    for index in 0..4 {
        add(&mut sum, index);
    }

    let points = black_box([Point { x: 1, y: 2 }; 3]);
    let mut copies = points;
    copies[black_box(1)].x = 10;
    sum += copies.iter().map(|point| point.x + point.y).sum::<i32>();
    sum += points[black_box(1)].x;

    let boxed: Vec<Point> = points.to_vec();
    let raw = boxed.as_ptr();
    // SAFETY: index 2 is in bounds.
    sum += unsafe { (*raw.add(black_box(2))).y };

    let word = black_box(Word { whole: 0x0003_0004 });
    // SAFETY: every bit pattern is a valid pair of u16.
    sum += unsafe { word.parts[0] as i32 + word.parts[1] as i32 };

    let function: fn(i32) -> i32 = black_box(double);
    let same: fn(i32) -> i32 = black_box(double);
    sum += function(5);
    sum += core::ptr::fn_addr_eq(function, same) as i32 * 100;

    let offset = black_box(7);
    let closure: &dyn Fn(i32) -> i32 = &move |value| value + offset;
    sum += closure(1);

    if std::panic::catch_unwind(|| black_box([1, 2])[black_box(5)]).is_err() {
        sum += 1000;
    }
    sum
}
