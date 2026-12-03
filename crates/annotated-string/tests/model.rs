use annotated_string::{AnnotatedRange, AnnotatedRope, ApplyAnnotation};
use rand::{RngExt, SeedableRng, rngs::SmallRng};

#[derive(Clone, Copy, Debug, PartialEq, Default)]
struct Mark(u32);

impl ApplyAnnotation<u32> for Mark {
	fn apply(&mut self, change: &u32) {
		self.0 = self.0 % 4 + change;
	}
}

type Model = Vec<(char, Mark)>;

fn chars(rope: &AnnotatedRope<Mark>) -> Model {
	rope.fragments()
		.into_iter()
		.flat_map(|(text, mark)| {
			let mark = *mark;
			text.flat_map(|part| part.chars())
				.map(move |c| (c, mark))
				.collect::<Vec<_>>()
		})
		.collect()
}

fn piece(rng: &mut SmallRng) -> (AnnotatedRope<Mark>, Model) {
	let mut rope = AnnotatedRope::new();
	let mut model = Vec::new();
	for _ in 0..rng.random_range(1..4) {
		let text = ["a", "bc", "\u{1F600}", "def", ""][rng.random_range(0..5)];
		let mark = Mark(rng.random_range(0..6));
		rope.append(AnnotatedRope::fragment(text, mark));
		model.extend(text.chars().map(|c| (c, mark)));
	}
	(rope, model)
}

#[test]
fn ropes_match_a_model_of_annotated_chars() {
	for seed in 0..12 {
		let mut rng = SmallRng::seed_from_u64(seed);
		let mut rope = AnnotatedRope::<Mark>::new();
		let mut model: Model = Vec::new();
		for step in 0..3000 {
			let len = model.len();
			let start = rng.random_range(0..=len);
			let end = (start + rng.random_range(0..8)).min(len);
			match rng.random_range(0..8) {
				0..=3 => {
					let (insert, added) = piece(&mut rng);
					rope.splice(start..end, Some(insert));
					model.splice(start..end, added);
				}
				4 => {
					rope.splice(start..end, None);
					model.drain(start..end);
				}
				5 => {
					let change = rng.random_range(1..5);
					rope.annotate_range(start..end, &change);
					for (_, mark) in &mut model[start..end] {
						mark.apply(&change);
					}
				}
				6 => {
					let (left, right) = rope.clone().split_at(start);
					assert_eq!(chars(&left), model[..start]);
					assert_eq!(chars(&right), model[start..]);
				}
				_ => {
					let (insert, added) = piece(&mut rng);
					rope.insert(start, insert);
					model.splice(start..start, added);
				}
			}
			assert_eq!(rope.len(), model.len(), "seed {seed} step {step}");
			if step % 25 == 0 {
				assert_eq!(chars(&rope), model, "seed {seed} step {step}");
				let from = rng.random_range(0..=model.len());
				let to = rng.random_range(from..=model.len());
				assert_eq!(chars(&rope.slice(from..to)), model[from..to]);
				if let Some(at) = (!model.is_empty()).then(|| rng.random_range(0..model.len())) {
					assert_eq!(rope.get(at), Some((model[at].0, &model[at].1)));
				}
			}
		}
		assert_eq!(chars(&rope), model);
		assert_eq!(
			rope.chars().collect::<String>(),
			model.iter().map(|(c, _)| c).collect::<String>()
		);
	}
}

#[test]
fn ranges_match_a_model_of_annotated_positions() {
	for seed in 0..12 {
		let mut rng = SmallRng::seed_from_u64(100 + seed);
		let mut range = AnnotatedRange::<u32>::new();
		let mut model: Vec<u32> = Vec::new();
		for step in 0..3000 {
			let len = model.len();
			let at = rng.random_range(0..=len);
			match rng.random_range(0..6) {
				0..=2 => {
					let size = rng.random_range(1..5);
					let data = rng.random_range(0..1000);
					range.insert(at, AnnotatedRange::with_size(size, data));
					model.splice(at..at, std::iter::repeat_n(data, size));
				}
				3 => {
					let end = (at + rng.random_range(0..8)).min(len);
					range.remove(at..end);
					model.drain(at..end);
				}
				4 => {
					let (left, right) = range.clone().split(at);
					let mut joined = left;
					joined.concat(right);
					range = joined;
				}
				_ => {
					let end = rng.random_range(at..=len);
					let slice = range.slice(at..end);
					assert_eq!(expand(&slice), model[at..end]);
				}
			}
			assert_eq!(range.len(), model.len());
			if step % 25 == 0 {
				assert_eq!(expand(&range), model, "seed {seed} step {step}");
				for _ in 0..4 {
					if !model.is_empty() {
						let at = rng.random_range(0..model.len());
						assert_eq!(range.get(at), Some(&model[at]));
					}
				}
			}
		}
	}
}

fn expand(range: &AnnotatedRange<u32>) -> Vec<u32> {
	let mut out = Vec::new();
	let mut next = 0;
	for (data, run) in range.iter() {
		assert_eq!(run.start, next);
		assert!(!run.is_empty());
		next = run.end;
		out.extend(run.map(|_| *data));
	}
	assert_eq!(next, range.len());
	out
}
