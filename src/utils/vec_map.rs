use dprint_core::formatting::bumpalo::Bump;
use dprint_core::formatting::bumpalo::collections::Vec;

/// A faster map for when the mapping is being done over keys going from 0..n
///
/// It's allocated in the arena.
pub struct VecMap<'a, T> {
  inner: Vec<'a, Option<T>>,
}

impl<'a, T> VecMap<'a, T> {
  pub fn with_capacity_in(capacity: usize, bump: &'a Bump) -> VecMap<'a, T> {
    let mut inner = Vec::with_capacity_in(capacity, bump);
    for _ in 0..capacity {
      inner.push(None);
    }

    VecMap { inner }
  }

  pub fn insert(&mut self, index: usize, value: T) {
    self.inner[index] = Some(value);
  }

  pub fn get(&self, index: usize) -> Option<&T> {
    self.inner.get(index).and_then(|value| value.as_ref())
  }

  pub fn remove(&mut self, index: usize) -> Option<T> {
    self.inner.get_mut(index).and_then(|value| value.take())
  }
}
