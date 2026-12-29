# Arena Memory Models & Design Decisions

To handle shared, cyclic, and batch-allocated data without the overhead and cycle complexity of reference-counted smart pointers (`shared_ptr` / `weak_ptr`), memory management is organized around three arena models:

---

## 1. Bump Arenas (`Arena`) — *Primary Choice*

A general-purpose, untyped region allocator that owns one or more contiguous memory slabs and allocates objects by incrementing a byte offset.

* **Capabilities:**
  * Stores any mix of types side by side in contiguous memory for high cache locality.
  * Grows by chaining new memory blocks rather than reallocating existing ones, keeping all existing pointers permanently valid.
  * Supports cyclic and multi-owner graphs using plain non-owning references (`ArenaRef<T>`) with zero reference-counting overhead.
  * Can be returned from functions or stored inside owning structs to keep data alive across scopes.
* **Limitations & Lifecycle:**
  * Does not support evicting or freeing individual objects in the middle of the buffer.
  * Cleans up all allocations in bulk when the arena goes out of scope (or reuses memory via full `reset()` or `save`/`restore` checkpoints).
* **Use Cases:** Batch data processing, parsers, ASTs/IRs, cyclic data structures, and phase-scoped workloads.

---

## 2. Pool / Slab Arenas (`Pool<T>`) — *For Uniform, Evictable Collections*

A typed arena dedicated to objects of a single fixed size, acting like a pre-allocated array with stable pointers.

* **Capabilities:**
  * Tracks empty slots via an intrusive free list stored directly inside dead slots (zero per-item metadata overhead).
  * Supports O(1) individual deletion (`pool.free(ptr)`) and immediate slot reuse without shifting elements or invalidating existing pointers.
* **Limitations:**
  * Restricted to a single object type `T` (or fixed byte size).
* **Use Cases:** Streaming workloads, network packets, uniform graph nodes, and long-lived collections where items are added and removed dynamically.

---

## 3. FAT-Style Handle Arenas (Slot Maps) — *Alternative for Dynamic Graphs*

An indexed arena inspired by a File Allocation Table (FAT), separating a stable **index table** (storing offsets and generation counters) from the **raw data buffer**.

* **Capabilities:**
  * Hands out lightweight integer handles (`{ index, generation }`) instead of raw pointers.
  * Supports individual deletion, slot reuse, stale-handle detection, and background memory compaction/defragmentation without breaking external references.
* **Trade-offs (Why Deferred):**
  * Adds an extra table lookup (indirection) on every read, hurting cache locality.
  * Requires per-entry metadata overhead and introduces fragmentation when storing mixed object sizes.
* **Use Cases:** Long-lived entity registries, dynamic caches, and systems requiring safe compaction.

---

## Summary Comparison

| Model | Mixed Types | Individual Eviction | Reference Type | Primary Trade-off |
| :--- | :--- | :--- | :--- | :--- |
| **Bump Arena** | Yes | No (bulk free/reset) | Direct pointer | Fastest allocation & traversal; no single-item delete |
| **Pool / Slab Arena** | No (single `T`) | Yes (O(1) free list) | Direct pointer | Instant reuse with zero overhead; fixed to one type |
| **FAT / Handle Arena** | Yes (with compaction) | Yes (via index table) | `{ index, gen }` handle | Supports compaction & safe deletion; extra indirection cost |
