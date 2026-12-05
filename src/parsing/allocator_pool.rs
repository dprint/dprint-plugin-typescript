use std::ops::Deref;
use std::sync::Arc;
use std::sync::Mutex;

use oxc_allocator::Allocator;

/// Keeps the memory the parser allocated the ASTs of formatted files in, so the
/// files parsed after them can reuse it instead of allocating it again for each file.
///
/// The memory is kept until it's cleared or the pool is dropped, so store the pool for
/// as long as it's useful to reuse the memory (ex. in a plugin's state). When an allocator
/// needed more memory than it started with, the pool keeps a single chunk that fits what it
/// used (plus an eighth), so the next file with as much to allocate doesn't need to grow
/// it again and the pool doesn't keep much more than it needs. The pool holds about as much
/// as the largest files that were parsed at the same time.
///
/// Cloning the pool is cheap and the clones share the same memory.
#[derive(Clone, Default)]
pub(crate) struct AllocatorPool {
  allocators: Arc<Mutex<Vec<Allocator>>>,
}

impl AllocatorPool {
  #[cfg(test)]
  pub fn new() -> Self {
    Self::default()
  }

  /// Frees the memory kept by the pool.
  ///
  /// The memory of allocators that are still taken is kept when they're given back.
  pub fn clear(&self) {
    self.lock_allocators().clear();
  }

  /// Takes an allocator to parse with, which is given back to the pool when it's dropped.
  pub fn take(&self) -> PooledAllocator<'_> {
    PooledAllocator {
      pool: self,
      allocator: self.take_allocator(),
    }
  }

  /// Gets an allocator from the pool, or a new one when it's empty.
  fn take_allocator(&self) -> Allocator {
    self.lock_allocators().pop().unwrap_or_default()
  }

  /// Resets the allocator and returns it to the pool.
  fn give_back(&self, mut allocator: Allocator) {
    let used_bytes = allocator.used_bytes();
    let capacity = allocator.capacity();
    // a reset only keeps the last chunk, which can be too small for what the allocator used or
    // much larger (ex. the parser reserves the tokens up front), so when the allocator grew,
    // its memory is replaced with one chunk that fits what it used
    allocator.reset();
    if allocator.capacity() < capacity {
      drop(allocator);
      allocator = Allocator::with_capacity(used_bytes + used_bytes / 8);
    }
    self.lock_allocators().push(allocator);
  }

  /// The number of allocators in the pool, which aren't taken.
  #[cfg(test)]
  pub fn len(&self) -> usize {
    self.lock_allocators().len()
  }

  fn lock_allocators(&self) -> std::sync::MutexGuard<'_, Vec<Allocator>> {
    // the allocators are still usable if a thread panicked while holding the lock
    self.allocators.lock().unwrap_or_else(|err| err.into_inner())
  }
}

/// An allocator taken from an [`AllocatorPool`], which is reset and given back to it when it's
/// dropped.
pub(crate) struct PooledAllocator<'a> {
  pool: &'a AllocatorPool,
  allocator: Allocator,
}

impl Deref for PooledAllocator<'_> {
  type Target = Allocator;

  fn deref(&self) -> &Allocator {
    &self.allocator
  }
}

impl Drop for PooledAllocator<'_> {
  fn drop(&mut self) {
    self.pool.give_back(std::mem::take(&mut self.allocator));
  }
}

#[cfg(test)]
mod test {
  use super::*;

  #[test]
  fn reuses_the_memory_of_dropped_allocators() {
    let pool = AllocatorPool::new();
    let allocator = pool.take_allocator();
    allocator.alloc_str("text");
    let capacity = allocator.capacity();
    pool.give_back(allocator);
    let allocator = pool.take_allocator();
    assert_eq!(allocator.capacity(), capacity);
    assert_eq!(allocator.used_bytes(), 0);
  }

  #[test]
  fn keeps_one_chunk_that_fits_what_an_allocator_used_when_it_grew() {
    fn alloc_600_kb(allocator: &Allocator) {
      for _ in 0..60 {
        allocator.alloc_slice_copy(&[0u8; 10_000]);
      }
    }

    let pool = AllocatorPool::new();
    let allocator = pool.take_allocator();
    alloc_600_kb(&allocator);
    pool.give_back(allocator);
    let allocator = pool.take_allocator();
    let capacity = allocator.capacity();
    assert!((600_000..700_000).contains(&capacity), "{capacity}");
    alloc_600_kb(&allocator);
    // it didn't need to grow
    assert_eq!(allocator.capacity(), capacity);
    pool.give_back(allocator);
    assert_eq!(pool.take_allocator().capacity(), capacity);
  }

  #[test]
  fn keeps_less_memory_when_the_last_chunk_of_an_allocator_was_larger_than_it_needed() {
    let pool = AllocatorPool::new();
    let allocator = pool.take_allocator();
    allocator.alloc_slice_copy(&[0u8; 15_000]);
    // doesn't fit in the first chunk, so a chunk twice as large is added for it
    allocator.alloc_slice_copy(&[0u8; 2_000]);
    assert!(allocator.capacity() > 45_000, "{}", allocator.capacity());
    pool.give_back(allocator);
    let capacity = pool.take_allocator().capacity();
    assert!((17_000..24_000).contains(&capacity), "{capacity}");
  }

  #[test]
  fn keeps_the_memory_of_allocators_that_did_not_grow() {
    let pool = AllocatorPool::new();
    pool.give_back(Allocator::with_capacity(100_000));
    let allocator = pool.take_allocator();
    let capacity = allocator.capacity();
    let address = allocator.alloc_slice_copy(&[0u8; 10_000]).as_ptr();
    pool.give_back(allocator);
    let allocator = pool.take_allocator();
    assert_eq!(allocator.capacity(), capacity);
    // the same memory is used again
    assert_eq!(allocator.alloc_slice_copy(&[0u8; 10_000]).as_ptr(), address);
  }

  #[test]
  fn frees_the_memory_when_cleared() {
    let pool = AllocatorPool::new();
    let allocator = pool.take_allocator();
    allocator.alloc_str("text");
    pool.give_back(allocator);
    pool.clear();
    assert_eq!(pool.take_allocator().capacity(), 0);
  }

  #[test]
  fn gives_back_a_taken_allocator_when_it_is_dropped() {
    let pool = AllocatorPool::new();
    let allocator = pool.take();
    allocator.alloc_str("text");
    let capacity = allocator.capacity();
    drop(allocator);
    let allocator = pool.take_allocator();
    assert_eq!(allocator.capacity(), capacity);
    assert_eq!(allocator.used_bytes(), 0);
  }

  #[test]
  fn is_send_and_sync() {
    fn assert_send_sync<T: Send + Sync>() {}
    assert_send_sync::<AllocatorPool>();
  }
}
