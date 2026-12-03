use std::time::Instant;

use annotated_string::AnnotatedRope;
use rand::{RngExt, SeedableRng, rngs::SmallRng};

fn cut(rope: &AnnotatedRope<u32>, from: usize, to: usize) -> AnnotatedRope<u32> {
	let (head, _) = rope.clone().split_at(to);
	head.split_at(from).1
}

fn run(size: usize, edits: usize) {
	let mut rng = SmallRng::seed_from_u64(1);
	let line = "fn main() { println!(\"hello, world\"); }\n";
	let text: String = line
		.repeat(size / line.len() + 1)
		.chars()
		.take(size)
		.collect();
	let mut rope = AnnotatedRope::fragment(&text, 0u32);
	let start = Instant::now();
	for i in 0..edits {
		let len = rope.len();
		let position = rng.random_range(len / 4..len * 3 / 4);
		if i % 5 == 4 {
			rope.remove(position..position + 1);
		} else {
			rope.insert(position, AnnotatedRope::fragment("x", i as u32 + 1));
		}
	}
	let edit = start.elapsed().as_secs_f64() * 1e6 / edits as f64;

	let cuts = 200;
	let start = Instant::now();
	let mut total = 0;
	for _ in 0..cuts {
		let len = rope.len();
		let position = rng.random_range(len / 4..len * 3 / 4);
		total += cut(&rope, position, position + 8).len();
	}
	let cut_us = start.elapsed().as_secs_f64() * 1e6 / cuts as f64;
	assert_eq!(total, cuts * 8);

	let start = Instant::now();
	let mut total = 0;
	for _ in 0..cuts {
		let len = rope.len();
		let position = rng.random_range(len / 4..len * 3 / 4);
		total += rope.slice(position..position + 8).len();
	}
	let slice_us = start.elapsed().as_secs_f64() * 1e6 / cuts as f64;
	assert_eq!(total, cuts * 8);

	let start = Instant::now();
	let mut found = 0;
	for _ in 0..1000 {
		let position = rng.random_range(0..rope.len());
		found += usize::from(rope.get(position).is_some());
	}
	let get_us = start.elapsed().as_secs_f64() * 1e6 / 1000.0;
	assert_eq!(found, 1000);
	let fragments = rope.fragments().into_iter().count();
	println!(
		"{:>5} KB, {edits} edits: edit {edit:.2} us, cut 8 chars {cut_us:.1} us, slice 8 chars {slice_us:.2} us, get {get_us:.2} us, {fragments} fragments",
		size / 1024
	);
}

fn main() {
	println!("release, mid-document edits (4 inserts : 1 remove), each insert its own annotation");
	for (size, edits) in [(100 << 10, 10_000), (1 << 20, 10_000), (1 << 20, 50_000)] {
		run(size, edits);
	}
}
