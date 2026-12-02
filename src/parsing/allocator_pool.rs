use std::sync::Arc;
use std::sync::Mutex;

use oxc_allocator::Allocator;

/// Keeps the memory the parser allocated the ASTs of dropped sources in, so the
/// sources parsed after them can reuse it instead of allocating it again for each file.
///
/// The memory is kept until it's cleared or the pool is dropped, so store the pool for
/// as long as it's useful to reuse the memory (ex. in a plugin's state). Each allocator
/// keeps the largest chunk it needed, so the pool holds about as much as the largest
/// files that were parsed at the same time.
///
/// Cloning the pool is cheap and the clones share the same memory.
#[derive(Clone, Default)]
pub struct AllocatorPool {
  allocators: Arc<Mutex<Vec<Allocator>>>,
}

impl AllocatorPool {
  pub fn new() -> Self {
    Self::default()
  }

  /// Frees the memory kept by the pool.
  ///
  /// The memory of sources parsed with the pool that are still alive is kept when they're dropped.
  pub fn clear(&self) {
    self.lock_allocators().clear();
  }

  /// Gets an allocator from the pool, or a new one when it's empty.
  pub(super) fn take(&self) -> Allocator {
    self.lock_allocators().pop().unwrap_or_default()
  }

  /// Resets the allocator and returns it to the pool.
  pub(super) fn give_back(&self, mut allocator: Allocator) {
    allocator.reset();
    self.lock_allocators().push(allocator);
  }

  fn lock_allocators(&self) -> std::sync::MutexGuard<'_, Vec<Allocator>> {
    // the allocators are still usable if a thread panicked while holding the lock
    self.allocators.lock().unwrap_or_else(|err| err.into_inner())
  }
}

#[cfg(test)]
mod test {
  use super::*;

  #[test]
  fn reuses_the_memory_of_dropped_allocators() {
    let pool = AllocatorPool::new();
    let allocator = pool.take();
    allocator.alloc_str("text");
    let capacity = allocator.capacity();
    pool.give_back(allocator);
    let allocator = pool.take();
    assert_eq!(allocator.capacity(), capacity);
    assert_eq!(allocator.used_bytes(), 0);
  }

  #[test]
  fn frees_the_memory_when_cleared() {
    let pool = AllocatorPool::new();
    let allocator = pool.take();
    allocator.alloc_str("text");
    pool.give_back(allocator);
    pool.clear();
    assert_eq!(pool.take().capacity(), 0);
  }

  #[test]
  fn is_send_and_sync() {
    fn assert_send_sync<T: Send + Sync>() {}
    assert_send_sync::<AllocatorPool>();
  }
}
