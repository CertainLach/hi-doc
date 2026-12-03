use std::{fmt, ops::Range};

use crate::ApplyAnnotation;

const CHUNK: usize = 64;

#[derive(Clone)]
struct Chunk<D> {
	len: usize,
	runs: Vec<(usize, D)>,
}

#[derive(Clone)]
pub struct AnnotatedRange<D> {
	chunks: Vec<Chunk<D>>,
	len: usize,
}

impl<D> Default for AnnotatedRange<D> {
	fn default() -> Self {
		Self {
			chunks: Vec::new(),
			len: 0,
		}
	}
}

impl<D: fmt::Debug> fmt::Debug for AnnotatedRange<D> {
	fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
		f.debug_list()
			.entries(self.iter().map(|(data, range)| (range, data)))
			.finish()
	}
}

fn split_runs<D: Clone>(runs: &mut Vec<(usize, D)>, offset: usize) -> usize {
	let mut start = 0;
	for index in 0..runs.len() {
		if start == offset {
			return index;
		}
		let len = runs[index].0;
		if offset < start + len {
			let data = runs[index].1.clone();
			runs[index].0 = offset - start;
			runs.insert(index + 1, (start + len - offset, data));
			return index + 1;
		}
		start += len;
	}
	runs.len()
}

fn remove_runs<D>(runs: &mut Vec<(usize, D)>, offset: usize, take: usize) {
	let mut first = 0;
	let mut start = 0;
	while start + runs[first].0 <= offset {
		start += runs[first].0;
		first += 1;
	}
	let end = offset + take;
	if end <= start + runs[first].0 {
		runs[first].0 -= take;
		if runs[first].0 == 0 {
			runs.remove(first);
		}
		return;
	}
	let head = offset - start;
	let mut last = first;
	let mut last_start = start;
	while last_start + runs[last].0 <= end {
		last_start += runs[last].0;
		last += 1;
		if last == runs.len() {
			break;
		}
	}
	if last < runs.len() {
		runs[last].0 -= end - last_start;
	}
	let keep_first = head > 0;
	if keep_first {
		runs[first].0 = head;
	}
	let from = if keep_first { first + 1 } else { first };
	runs.drain(from..last);
}

impl<D> AnnotatedRange<D> {
	pub fn is_empty(&self) -> bool {
		self.len == 0
	}
	pub fn len(&self) -> usize {
		self.len
	}
	pub fn iter(&self) -> Annotations<'_, D> {
		Annotations {
			chunks: self.chunks.iter(),
			runs: [].iter(),
			start: 0,
		}
	}
}

impl<D: Clone> AnnotatedRange<D> {
	pub fn new() -> Self {
		Self::default()
	}
	pub fn with_size(size: usize, data: D) -> Self {
		let mut out = Self::new();
		out.append(size, data);
		out
	}
	pub fn append(&mut self, size: usize, data: D) {
		if size == 0 {
			return;
		}
		self.len += size;
		match self.chunks.last_mut() {
			Some(chunk) if chunk.runs.len() < CHUNK => {
				chunk.len += size;
				chunk.runs.push((size, data));
			}
			_ => self.chunks.push(Chunk {
				len: size,
				runs: vec![(size, data)],
			}),
		}
	}

	fn locate(&self, pos: usize) -> (usize, usize) {
		let mut start = 0;
		for (index, chunk) in self.chunks.iter().enumerate() {
			if pos < start + chunk.len {
				return (index, pos - start);
			}
			start += chunk.len;
		}
		(self.chunks.len(), pos - start)
	}

	fn rebalance(&mut self, index: usize) {
		let chunk = &mut self.chunks[index];
		if chunk.runs.len() <= 2 * CHUNK {
			return;
		}
		let rest = chunk.runs.split_off(CHUNK);
		let moved: usize = rest.iter().map(|(len, _)| len).sum();
		chunk.len -= moved;
		self.chunks.insert(
			index + 1,
			Chunk {
				len: moved,
				runs: rest,
			},
		);
		self.rebalance(index + 1);
	}

	pub fn insert(&mut self, pos: usize, value: Self) {
		if value.len == 0 {
			return;
		}
		assert!(pos <= self.len);
		if pos == self.len {
			self.concat(value);
			return;
		}
		let (index, offset) = self.locate(pos);
		let chunk = &mut self.chunks[index];
		let at = split_runs(&mut chunk.runs, offset);
		chunk.len += value.len;
		chunk
			.runs
			.splice(at..at, value.chunks.into_iter().flat_map(|c| c.runs));
		self.len += value.len;
		self.rebalance(index);
	}

	pub fn remove(&mut self, range: Range<usize>) {
		let pos = range.start;
		let mut size = range.len();
		if size == 0 {
			return;
		}
		assert!(pos <= self.len - size);
		self.len -= size;
		while size > 0 {
			let (index, offset) = self.locate(pos);
			let chunk = &mut self.chunks[index];
			let take = size.min(chunk.len - offset);
			remove_runs(&mut chunk.runs, offset, take);
			chunk.len -= take;
			size -= take;
			if chunk.runs.is_empty() {
				self.chunks.remove(index);
			}
		}
	}

	pub fn concat(&mut self, other: Self) {
		for chunk in other.chunks {
			for (len, data) in chunk.runs {
				self.append(len, data);
			}
		}
	}

	pub fn split(mut self, offset: usize) -> (Self, Self) {
		assert!(offset <= self.len);
		let right = self.slice(offset..self.len);
		self.remove(offset..self.len);
		(self, right)
	}

	/// Annotations of `range`, as a range of its own starting at 0.
	pub fn slice(&self, range: Range<usize>) -> Self {
		assert!(range.start <= range.end && range.end <= self.len);
		let mut out = Self::new();
		if range.is_empty() {
			return out;
		}
		let (first, mut skip) = self.locate(range.start);
		let mut left = range.len();
		for chunk in &self.chunks[first..] {
			for (len, data) in &chunk.runs {
				if skip >= *len {
					skip -= len;
					continue;
				}
				let take = (len - skip).min(left);
				skip = 0;
				out.append(take, data.clone());
				left -= take;
				if left == 0 {
					return out;
				}
			}
		}
		out
	}

	pub fn get(&self, pos: usize) -> Option<&D> {
		if self.len == 0 {
			return None;
		}
		let (index, mut offset) = self.locate(pos.min(self.len - 1));
		for (len, data) in &self.chunks[index].runs {
			if offset < *len {
				return Some(data);
			}
			offset -= len;
		}
		None
	}
	// Make sure a run starts at pos
	fn cut(&mut self, pos: usize) {
		debug_assert!(pos <= self.len);
		if pos == self.len {
			return;
		}
		let (index, offset) = self.locate(pos);
		split_runs(&mut self.chunks[index].runs, offset);
		self.rebalance(index);
	}
}

impl<D: Clone + PartialEq> AnnotatedRange<D> {
	// If a run starts at pos and equals the run before it, merge the two
	fn merge_hint(&mut self, pos: usize) {
		if pos == 0 || pos >= self.len {
			return;
		}
		let (index, offset) = self.locate(pos);
		let mut start = 0;
		let Some(run) = self.chunks[index].runs.iter().position(|(len, _)| {
			let here = start;
			start += len;
			here == offset
		}) else {
			return;
		};
		let (prev_chunk, prev_run) = if run > 0 {
			(index, run - 1)
		} else {
			(index - 1, self.chunks[index - 1].runs.len() - 1)
		};
		if self.chunks[prev_chunk].runs[prev_run].1 != self.chunks[index].runs[run].1 {
			return;
		}
		let (len, _) = self.chunks[index].runs.remove(run);
		self.chunks[index].len -= len;
		self.chunks[prev_chunk].runs[prev_run].0 += len;
		self.chunks[prev_chunk].len += len;
		if self.chunks[index].runs.is_empty() {
			self.chunks.remove(index);
		}
	}
}

impl<D: Clone + PartialEq + fmt::Debug> AnnotatedRange<D> {
	pub fn apply_meta<T>(&mut self, range: Range<usize>, change: &T)
	where
		D: ApplyAnnotation<T>,
	{
		self.cut(range.start);
		self.cut(range.end);
		if !range.is_empty() {
			let (first, mut skip) = self.locate(range.start);
			let mut left = range.len();
			'chunks: for chunk in &mut self.chunks[first..] {
				for (len, data) in &mut chunk.runs {
					if skip > 0 {
						skip -= *len;
						continue;
					}
					data.apply(change);
					left -= *len;
					if left == 0 {
						break 'chunks;
					}
				}
			}
		}
		self.merge_hint(range.start);
		self.merge_hint(range.end);
	}
}

pub struct Annotations<'a, D> {
	chunks: std::slice::Iter<'a, Chunk<D>>,
	runs: std::slice::Iter<'a, (usize, D)>,
	start: usize,
}
impl<'a, D> Iterator for Annotations<'a, D> {
	type Item = (&'a D, Range<usize>);

	fn next(&mut self) -> Option<Self::Item> {
		loop {
			if let Some((len, data)) = self.runs.next() {
				let start = self.start;
				self.start += len;
				return Some((data, start..self.start));
			}
			self.runs = self.chunks.next()?.runs.iter();
		}
	}
}

#[test]
fn assoc_smoke() {
	let mut data = <AnnotatedRange<char>>::new();
	data.insert(0, AnnotatedRange::with_size(3, 'a'));
	data.insert(2, AnnotatedRange::with_size(1, 'c'));
	data.insert(0, AnnotatedRange::with_size(3, 'b'));
	data.remove(1..3);
}

#[test]
fn remove_tail_leaves_no_empty_range() {
	let mut data = <AnnotatedRange<char>>::new();
	data.append(2, 'a');
	data.append(2, 'b');
	data.remove(1..4);
	assert_eq!(data.iter().collect::<Vec<_>>(), [(&'a', 0..1)]);

	data.remove(0..1);
	assert_eq!(data.iter().count(), 0);
}

#[cfg(test)]
#[derive(Clone, Debug, PartialEq)]
struct Shade(u8);

#[cfg(test)]
impl ApplyAnnotation<u8> for Shade {
	fn apply(&mut self, change: &u8) {
		self.0 = *change;
	}
}

#[test]
fn annotating_up_to_the_end_leaves_no_empty_range() {
	let mut data = AnnotatedRange::with_size(4, Shade(0));
	data.apply_meta(2..4, &1);
	assert_eq!(
		data.iter().collect::<Vec<_>>(),
		[(&Shade(0), 0..2), (&Shade(1), 2..4)]
	);
	data.apply_meta(2..4, &0);
	assert_eq!(data.iter().collect::<Vec<_>>(), [(&Shade(0), 0..4)]);
}
