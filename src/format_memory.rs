use dprint_core::formatting::ArenaPool;

use super::parsing::AllocatorPool;

/// The memory that formatting reuses between files, which is the memory the files are
/// parsed into and the memory their print items are generated in.
///
/// The memory is kept until it's cleared or this is dropped, so keep one around for all
/// the files that are formatted (ex. in a plugin's state). It holds about as much as the
/// largest files that were formatted at the same time.
///
/// Cloning it is cheap and the clones share the same memory.
#[derive(Clone, Default)]
pub struct FormatMemory {
  pub(crate) arena_pool: ArenaPool,
  pub(crate) allocator_pool: AllocatorPool,
}

impl FormatMemory {
  pub fn new() -> Self {
    Self::default()
  }

  /// Gets the pool to parse with, for parsing a source to format with
  /// [`format_parsed_source`](crate::format_parsed_source).
  pub fn allocator_pool(&self) -> &AllocatorPool {
    &self.allocator_pool
  }

  /// Frees the memory that's kept.
  ///
  /// The memory of what's still being formatted is kept once it's done.
  pub fn clear(&self) {
    self.arena_pool.clear();
    self.allocator_pool.clear();
  }
}
