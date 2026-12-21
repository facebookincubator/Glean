/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 * All rights reserved.
 *
 * This source code is licensed under the BSD-style license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include "glean/rts/error.h"
#include "glean/rts/id.h"
#include "glean/rts/ownership/setu32.h"

#include <folly/Hash.h>
#include <folly/container/F14Map.h>
#include <folly/container/F14Set.h>
#include <variant>
#include <vector>

namespace facebook {
namespace glean {
namespace rts {

/// Identifies a node in a DB's ownership DAG. Units (leaves) and sets share
/// one UsetId space: within a DB, IDs below Usets::getFirstId() are leaf
/// UnitIds and IDs at or above it are promoted set IDs. Across a stack of DBs
/// the ranges are disjoint and increasing up the stack (see Usets).
using UsetId = uint32_t;
constexpr UsetId INVALID_USET = 0xffffffff;
constexpr UsetId SPECIAL_USET = 0xfffffffe; // special value as a sentinel

enum SetOp { Or, And };

/**
 * A set expression
 *
 * Elements of the set are
 *    0 ... MAX_UNIT_ID   : units
 *    MAX_UNIT_ID+1 ...   : sets
 *
 * facts with this owner set are visible if and only if:
 *     Or => any of the members of the set are visible
 *     And => all the members of the set are visible
 */
template <typename Set>
struct SetExpr {
  SetOp op;
  Set set;

  bool operator==(const SetExpr<Set>& other) const& {
    return op == other.op && set == other.set;
  }
};

/**
 * A ref-counted ownership set expression (`SetExpr<SetU32>`) stored
 * uniquely by `Usets` below. Includes a memoized hash and a `UsetId`
 * assigned on promotion (when the set becomes the ownership set of at
 * least one fact).
 */
struct Uset {
  explicit Uset(SetU32 s, uint32_t r = 0) : exp({Or, std::move(s)}), refs(r) {}
  explicit Uset(SetU32 s, SetOp op = Or, uint32_t r = 0)
      : exp({op, std::move(s)}), refs(r) {}

  void rehash() {
    hash = exp.set.hash(exp.op); // don't forget to include op in the hash
  }

  void use(int32_t n) {
    refs += n;
  }

  void drop() {
    if (--refs == 0) {
      delete this;
    }
  }

  void* link() const {
    return ptr;
  }

  void link(void* p) {
    ptr = p;
  }

  /** The set */
  SetExpr<SetU32> exp;

  /** The set's hash which must be memoized explicitly via `rehash`. */
  size_t hash;

  /** Reference count */
  uint32_t refs;

  /**
   * Once a set is promoted to the DB (i.e. it is the ownership set of
   * at least one fact), we assign it a 32-bit ID. Before it is promoted,
   * id is INVALID_USET.
   */
  UsetId id = INVALID_USET;

  /** Whether this set has been promoted (assigned a persistent UsetId by
   * Usets::promote()). */
  bool promoted() const {
    return id != INVALID_USET;
  }

  /// OR() for OR and AND() for AND: op(x, identity) = x.
  bool isIdentityFor(SetOp op) const {
    return exp.set.empty() && exp.op == op;
  }

  /// AND() for OR and OR() for AND: op(x, absorbing) = absorbing.
  bool isAbsorbingFor(SetOp op) const {
    return exp.set.empty() && exp.op != op;
  }

  /**
   * Generic pointer used temporarily for a variety of things - it is much
   * faster than a F14FastMap<Uset *, T>.
   */
  void* ptr = nullptr;

  struct Eq {
    bool operator()(const Uset* x, const Uset* y) const {
      return x == y || x->exp == y->exp;
    }
  };

  struct Hash {
    using folly_is_avalanching = std::true_type;
    size_t operator()(const Uset* x) const {
      return x->hash;
    }
  };

  using MutableEliasFanoList = SetU32::MutableEliasFanoList;
  SetExpr<MutableEliasFanoList> toEliasFano(UsetId max) const;
};

/**
 * Deduplicating store for `Uset` objects. Uses content-based hashing
 * and equality (via F14FastSet) to guarantee each distinct set is stored
 * exactly once. Manages `Uset` lifetimes via reference counting, and
 * assigns persistent `UsetId`s to sets that are promoted (i.e. needed
 * as the ownership set of at least one fact).
 */
struct Usets {
  explicit Usets(uint32_t firstId) : firstId(firstId), nextId(firstId) {}

  Usets(Usets&& other) noexcept : firstId(other.firstId), nextId(other.nextId) {
    std::swap(usets, other.usets);
    std::swap(idIndex_, other.idIndex_);
    stats = other.stats;
  }
  Usets(const Usets&) = delete;
  Usets& operator=(const Usets&) = delete;
  Usets& operator=(Usets&&) = delete;

  ~Usets() {
    // We can't delete the Usets before destroying the `usets` map because
    // the latter might access hashes in its destructor.
    std::vector<Uset*> refs;
    refs.reserve(usets.size());
    refs.insert(refs.end(), usets.begin(), usets.end());
    usets.clear();
    for (auto ref : refs) {
      delete ref;
    }
  }

  template <typename F>
  void foreach(F&& f) {
    for (auto entry : usets) {
      f(entry);
    }
  }

  /** Insert a Uset into the deduplicated store.  If an equal set already
   *  exists, the existing one is returned and its refs are increased by
   *  entry->refs; the caller is responsible for freeing the rejected
   *  duplicate.  Otherwise entry is adopted and returned as-is. */
  Uset* add(Uset* entry) {
    entry->rehash();
    const auto [p, added] = usets.insert(entry);
    if (added) {
      entry->exp.set.shrink_to_fit();
      ++stats.adds;
      stats.bytes += entry->exp.set.bytes();
      return entry;
    } else {
      ++stats.dups;
      use(*p, entry->refs);
      return *p;
    }
  }

  /** Owning variant of add(): if the set is a duplicate the
   *  unique_ptr is left intact (caller frees); otherwise ownership
   *  is released to the store. */
  Uset* add(std::unique_ptr<Uset> entry) {
    auto p = add(entry.get());
    if (p == entry.get()) {
      entry.release();
    }
    return p;
  }

  /// Return a fact owner without assigning an ID just for propagation.
  /// As with add(), the caller takes one reference per fact with use().
  Uset* addOr(const std::vector<UsetId>& members);

  /// Combine units and already simplified expressions. OR() is false and
  /// AND() is true. Both have real IDs, distinct from an absent owner.
  UsetId anyOf(const std::vector<UsetId>& members) {
    return make(Or, members);
  }

  UsetId allOf(const std::vector<UsetId>& members) {
    return make(And, members);
  }

  /// Intern an expression and return its promoted ID.
  /// Its members and operation are preserved; promotion keeps it alive.
  UsetId intern(std::unique_ptr<Uset> expression) {
    auto* canonical = add(std::move(expression));
    promote(canonical);
    return canonical->id;
  }

  /** Convenience: wrap a bare SetU32 in a new Uset and add it. */
  Uset* add(SetU32 set, uint32_t refs = 0) {
    return add(std::unique_ptr<Uset>(new Uset(std::move(set), refs)));
  }

  /** Find an existing Uset whose content equals entry (by hash+equality),
   *  or return nullptr.  Does not modify ref counts. */
  Uset* lookup(Uset* entry) const {
    entry->rehash();
    auto it = usets.find(entry);
    if (it != usets.end()) {
      return *it;
    } else {
      return nullptr;
    }
  }

  /** Compute the OR of two owners by the rules of `make(Or, ...)`. Unlike
   *  make(), the owners need no ID and the result is not promoted.
   *  May return one of the inputs if it already subsumes the other.
   *  The returned Uset has refs bumped by 1 (either via add() for a
   *  new set, or use() if an existing input was reused). */
  Uset* merge(Uset* left, Uset* right) {
    // OR(x, AND()) = AND(). OR() needs no case: it adds nothing to a union.
    if (left->isAbsorbingFor(Or) || right->isAbsorbingFor(Or)) {
      auto* always = left->isAbsorbingFor(Or) ? left : right;
      use(always, 1);
      return always;
    }
    SetU32 leftSingle;
    SetU32 rightSingle;
    const auto& l = orMembers(left, leftSingle);
    const auto& r = orMembers(right, rightSingle);
    SetU32 set;
    auto res = SetU32::merge(set, l, r);
    if (res == &set) {
      return add(std::move(set), 1);
    } else {
      auto& owner = res == &l ? left : right;
      use(owner, 1);
      return owner;
    }
  }

  /** OR a base fact's owner, given as a set of members, with a local
   *  owner. Same rules and ref-count semantics as the two-Uset merge above. */
  Uset* merge(SetU32 left, Uset* right) {
    // OR(x, AND()) = AND()
    if (right->isAbsorbingFor(Or)) {
      use(right, 1);
      return right;
    }
    SetU32 rightSingle;
    const auto& r = orMembers(right, rightSingle);
    SetU32 set;
    auto res = SetU32::merge(set, left, r);
    if (res == &set) {
      return add(std::move(set), 1);
    } else {
      if (res == &r) {
        use(right, 1);
        return right;
      } else {
        return add(std::move(left), 1);
      }
    }
  }

  /** Increment a Uset's ref count (keeps it alive across drops). */
  void use(Uset* set, uint32_t refs = 1) {
    set->refs += refs;
  }

  /** Decrement a Uset's ref count.  When refs reaches 0 the Uset is
   *  removed from the store and deleted.  Must not be called on a
   *  promoted Uset whose refs would reach 0 (asserted). */
  void drop(Uset* uset) {
    assert(uset->refs != 0);
    --uset->refs;
    if (uset->refs == 0) {
      assert(!uset->promoted());
      usets.erase(uset);
      stats.bytes -= uset->exp.set.bytes();
      delete uset;
    }
  }

  /**
   * Promote a transient set to a persistent one by assigning it a unique
   * UsetId. No-op if already promoted.
   * Reports ID exhaustion before changing the set or counter.
   */
  void promote(Uset* uset) {
    if (!uset->promoted()) {
      if (nextId >= SPECIAL_USET) {
        error("ownership expression ID range exhausted");
      }
      uset->id = nextId++;
      // Bump the ref count so it outlives any transient users
      ++uset->refs;
      ++stats.promoted;
      idIndex_.push_back(uset);
    }
  }

  Uset* FOLLY_NULLABLE lookupById(UsetId id) const {
    if (id < firstId || id >= firstId + idIndex_.size()) {
      return nullptr;
    }
    return idIndex_[id - firstId];
  }

  /// Pass every promoted set to `f`, in UsetId order.
  template <typename F>
  void foreachPromoted(F&& f) const {
    for (auto uset : idIndex_) {
      f(uset);
    }
  }

  size_t size() const {
    return usets.size();
  }

  struct Stats {
    size_t bytes = 0;
    size_t promoted = 0;

    size_t adds = 0;
    size_t dups = 0;
  };

  const Stats& statistics() const {
    return stats;
  }

  /** The first UsetId used for promoted sets. IDs below this are
   *  leaf UnitIds; IDs at or above it are promoted set IDs. */
  UsetId getFirstId() const {
    return firstId;
  }

  /** The next UsetId that will be assigned by promote(). */
  UsetId getNextId() const {
    return nextId;
  }

  /** Pass every set to `f`, which takes ownership, leaving this empty. */
  template <typename F>
  void release(F&& f) {
    for (auto uset : usets) {
      f(uset);
    }
    usets.clear();
    idIndex_.clear();
  }

  using MutableEliasFanoList = SetU32::MutableEliasFanoList;
  /** Serialize all promoted sets to Elias-Fano encoding.  `max` is an
   *  exclusive upper bound on every element in every set (used as the
   *  universe size for Elias-Fano).  Returns one entry per promoted
   *  set, in UsetId order. */
  std::vector<SetExpr<MutableEliasFanoList>> toEliasFano(UsetId max);

 private:
  /// `op(members)` simplified: the ID of the expression it reduces to, or
  /// the expression to store. It reads the store and never changes it.
  std::variant<UsetId, SetExpr<SetU32>> simplify(
      SetOp op,
      const std::vector<UsetId>& members) const;

  /// The ID of `op(members)` simplified, interning it if it is new.
  UsetId make(SetOp op, const std::vector<UsetId>& members);

  /// The members `owner` adds when merge() puts it in an OR:
  /// - an OR adds its own members: OR(OR(a, b), c) = OR(a, b, c);
  /// - an AND stays whole, as one member that is its ID: OR(AND(a, b), c).
  ///   An AND without an ID is promoted first, and the returned set is
  ///   `single`, which then holds just that ID.
  const SetU32& orMembers(Uset* owner, SetU32& single) {
    if (owner->exp.op == Or) {
      return owner->exp.set;
    }
    promote(owner);
    single.append(owner->id);
    return single;
  }

  folly::F14FastSet<Uset*, Uset::Hash, Uset::Eq> usets;
  std::vector<Uset*> idIndex_;
  Stats stats;
  const UsetId firstId;
  UsetId nextId;
};

/**
 * The sets stored in a DB, deduplicated by content. Unlike Usets, it never
 * assigns IDs: each set is added with the ID that the DB gave it.
 */
struct StoredUsets {
  /** The stored set equal to `uset`, or nullptr. */
  Uset* FOLLY_NULLABLE lookup(Uset* uset) const {
    return sets_.lookup(uset);
  }

  /** Store `uset` under `id` unless an equal set is already stored.
   *  Returns the stored set and whether `uset` was added. */
  std::pair<Uset*, bool> add(std::unique_ptr<Uset> uset, UsetId id) {
    auto stored = sets_.add(uset.get());
    if (stored != uset.get()) {
      return {stored, false};
    }
    uset.release()->id = id;
    return {stored, true};
  }

  /** Store every set of `usets`, which must all be promoted and new. */
  void add(Usets&& usets) {
    usets.release([&](Uset* uset) {
      CHECK(uset->promoted());
      CHECK(sets_.add(uset) == uset);
    });
  }

  const Usets::Stats& statistics() const {
    return sets_.statistics();
  }

 private:
  // Only deduplicates. StoredUsets never promotes or drops sets in it, so
  // their ref counts are unused.
  Usets sets_{0};
};

// NOLINTNEXTLINE(facebook-avoid-non-const-global-variables)
extern size_t merge_cache_size;

/**
 * Deferred, balanced merge engine for ownership-set propagation.
 *
 * Instead of merging sets one-by-one as references are discovered
 * (O(n) sequential unions), sets are queued per fact ID and merged
 * all at once in a balanced binary-reduction tree when the fact is
 * finally processed. A bounded LRU cache (split into two
 * semi-spaces) memoizes pairwise merges to avoid redundant work.
 *
 * Memory is bounded: when the queued data exceeds 1 GB the caller
 * can trigger an early flush (see completeOwnership in ownership.cpp).
 */
struct UsetsMerge {
  struct CacheKey {
    Uset* a;
    Uset* b;

    CacheKey(Uset* x, Uset* y) {
      // Normalize as order doesn't matter. (A∪B = B∪A)
      a = (x < y) ? x : y;
      b = (x < y) ? y : x;
    }

    bool operator==(const CacheKey& o) const {
      return (a == o.a && b == o.b);
    }

    size_t hash() const {
      return folly::hash::hash_combine(a->hash, b->hash);
    }
  };

  struct CacheKeyHash {
    size_t operator()(const CacheKey& k) const {
      return k.hash();
    }
  };

  /** Bounded merge-result cache with approximate LRU.
   *
   *  Two semi-spaces (new, old) are used.  Inserts go into new;
   *  when new reaches max_size, old is evicted (dropping refs on
   *  all its keys and values) and new is rotated into old.  Both
   *  semi-spaces are consulted on lookup.
   *
   *  Invariant: every Uset* stored as a key or value in either
   *  semi-space has had usets.use() called on it, so it stays alive
   *  until the cache entry is evicted. */
  struct Cache {
    using Map = folly::F14FastMap<CacheKey, Uset*, CacheKeyHash>;

    struct Stats {
      size_t hits = 0;
      size_t misses = 0;

      double hitRate() const {
        size_t total = hits + misses;
        return total > 0 ? (hits * 100.0 / total) : 0.0;
      }
    };

   private:
    Map new_cache;
    Map old_cache;
    Usets& usets;
    size_t max_size;
    Stats stats;

    /** Drop refs on all entries in old_cache and clear it. */
    void evictOldCache() {
      for (auto& [key, value] : old_cache) {
        usets.drop(key.a);
        usets.drop(key.b);
        usets.drop(value);
      }
      old_cache.clear();
    }

   public:
    Cache(size_t max_size, Usets& usets) : usets(usets), max_size(max_size) {}

    Uset* find(const CacheKey& key) {
      auto it = new_cache.find(key);
      if (it != new_cache.end()) {
        stats.hits += 1;
        return it->second;
      }
      it = old_cache.find(key);
      if (it != old_cache.end()) {
        stats.hits += 1;
        return it->second;
      }
      stats.misses += 1;
      return nullptr;
    }

    void insert(const CacheKey& key, Uset* value) {
      if (new_cache.size() >= max_size) {
        evictOldCache();
        std::swap(old_cache, new_cache);
      }
      new_cache.insert({key, value});
      usets.use(key.a);
      usets.use(key.b);
      usets.use(value);
    }

    const Stats& statistics() const {
      return stats;
    }

    void clear() {
      evictOldCache();
      std::swap(old_cache, new_cache);
      evictOldCache();
    }
  };

 private:
  Usets& usets;
  Cache cache{merge_cache_size, usets};

  // Map from fact id to the vector of corresponding usets that have to be
  // merged. A vector can contain duplicates, but it still performs better than
  // set
  folly::F14FastMap<Id, std::vector<Uset*>> refs;
  size_t usets_count = 0;

  /** Balanced binary-reduction merge of a vector of Usets.
   *  Pairs are merged bottom-up until a single result remains.
   *  Each intermediate merge goes through the cache. */
  Uset* mergeUsets(std::vector<Uset*>& setsToMerge) {
    CHECK(!setsToMerge.empty());
    if (setsToMerge.size() == 1) {
      return setsToMerge[0];
    }

    while (setsToMerge.size() > 1) {
      size_t numPairs = setsToMerge.size() / 2;
      std::vector<Uset*> result(numPairs + (setsToMerge.size() % 2), nullptr);

      for (size_t i = 0; i < numPairs; ++i) {
        result[i] = merge(setsToMerge[i * 2], setsToMerge[i * 2 + 1]);
      }

      if (setsToMerge.size() % 2 == 1) {
        result[numPairs] = setsToMerge.back();
      }

      setsToMerge.swap(result);
    }

    return setsToMerge[0];
  }

  /** Merge two Usets, consulting the cache first.  On a miss the
   *  result is inserted into the cache (bumping refs on both keys
   *  and the value).  In either case, refs on setA and setB are
   *  dropped (the cache or the caller now owns them). */
  Uset* merge(Uset* setA, Uset* setB) {
    CacheKey key(setA, setB);
    if (auto* cached = cache.find(key)) {
      usets.use(cached);
      usets.drop(setA);
      usets.drop(setB);
      return cached;
    }
    Uset* merged = usets.merge(setA, setB);
    cache.insert(key, merged);
    usets.drop(setA);
    usets.drop(setB);
    return merged;
  }

 public:
  explicit UsetsMerge(Usets& usets_) : usets(usets_) {}

  /** Queue `uset` for later merging into factId's ownership set.
   *  Bumps uset's ref count to keep it alive while queued.
   *  Returns true if nothing was queued for factId before. */
  bool addUset(Id factId, Uset* uset) {
    auto [it, inserted] = refs.try_emplace(factId);
    it->second.push_back(uset);
    usets.use(uset);
    usets_count += 1;
    return inserted;
  }

  /** Merge all queued sets for factId (plus `uset` if non-null)
   *  into a single result via balanced reduction, then clear the
   *  queue for factId.  The returned Uset's only ref is held by
   *  the merge cache — the caller must use() or promote() it to
   *  keep it alive across cache evictions. */
  Uset* addUsetAndMerge(Id factId, Uset* uset) {
    if (uset) {
      addUset(factId, uset);
    }

    auto factUsets = refs[factId];
    usets_count -= factUsets.size();
    auto merged = mergeUsets(factUsets);
    refs.erase(factId);

    return merged;
  }

  /** Approximate memory footprint of the pending-merge queue. */
  size_t bytes() const {
    return refs.getAllocatedMemorySize() + usets_count * sizeof(Uset*);
  }

  const Cache::Stats& statistics() const {
    return cache.statistics();
  }

  /** Snapshot of all fact IDs that currently have queued merges. */
  auto factIds() const {
    std::vector<Id> factIds;
    factIds.reserve(refs.size());
    for (const auto& [key, _] : refs) {
      factIds.push_back(key);
    }
    return factIds;
  }

  /** Whether factId has any queued (not-yet-merged) sets. */
  bool contains(Id factId) {
    return refs.contains(factId);
  }

  /** Drop all cached merge results and discard all pending queues. */
  void clear() {
    cache.clear();
    refs.clear();
    usets_count = 0;
  }
};

} // namespace rts
} // namespace glean
} // namespace facebook
