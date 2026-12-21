/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 * All rights reserved.
 *
 * This source code is licensed under the BSD-style license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include "glean/rts/ownership.h"
#include "glean/rts/ownership/acl.h"
#include "glean/rts/ownership/uset.h"

#include <folly/Optional.h>
#include <folly/container/F14Map.h>

#include <cstdint>
#include <functional>
#include <optional>
#include <string>
#include <utility>
#include <vector>

namespace facebook::glean::rts {

/// Associates facts with pointers to their ownership expressions.
/// Dense index i represents fact startingId + i. A null slot has no owner.
/// Sparse keys are absolute fact IDs below startingId. The map contains only
/// base facts with an ownership contribution from this layer.
struct FactOwnership {
  Id startingId;
  std::vector<Uset*> dense;
  folly::F14FastMap<uint64_t, Uset*> sparse;
};

/// Every non-null fact owner holds a reference in the expression store.
struct OwnershipExpressionStore {
  OwnershipExpressionStore(Usets expressions, Id startingId)
      : expressions(std::move(expressions)), factOwners{startingId, {}, {}} {}

  virtual ~OwnershipExpressionStore() = default;
  virtual OwnershipKind kind() const noexcept = 0;

  Usets expressions;
  FactOwnership factOwners;

 protected:
  OwnershipExpressionStore(OwnershipExpressionStore&&) noexcept = default;
  OwnershipExpressionStore(const OwnershipExpressionStore&) = delete;
  OwnershipExpressionStore& operator=(const OwnershipExpressionStore&) = delete;
  OwnershipExpressionStore& operator=(OwnershipExpressionStore&&) = delete;
};

/// Visibility expressions for the source units directly owning facts,
/// before propagation through fact references. Each expression is a flat
/// OR of source-unit IDs: every unit that owns the fact, which may be
/// several when several units wrote the same fact.
struct VisibilityOwnershipExpressions final : OwnershipExpressionStore {
  using OwnershipExpressionStore::OwnershipExpressionStore;

  OwnershipKind kind() const noexcept override {
    return OwnershipKind::Visibility;
  }
};

/// Resolves a source-unit ID to its path, or none for a unit that is not a
/// file, such as a special unit some indexers use.
using SourcePathLookup = std::function<folly::Optional<std::string>(UnitId)>;

/// How to translate visibility owners into accessibility owners. Unit IDs
/// are shared across the stack, so new expressions must follow both this
/// layer's units and the base layer's expressions.
class AccessibilityConfig {
 public:
  /// Throws unless `firstExpression` leaves room for expression IDs, every
  /// group in `rules` is a unit below it, and `sourcePath` is set.
  AccessibilityConfig(
      UsetId firstExpression,
      DirectoryACLRules rules,
      SourcePathLookup sourcePath);

  /// The ID of this layer's first accessibility expression.
  UsetId firstExpression() const {
    return firstExpression_;
  }

  /// The rules covering the file of source unit `unit`, or none for a unit
  /// that is not a file.
  folly::Optional<Conjunction<Disjunction<UnitId>>> rulesFor(UnitId unit) const;

 private:
  UsetId firstExpression_;
  DirectoryACLRules rules_;
  SourcePathLookup sourcePath_;
};

/// The ownership kinds to compute.
struct OwnershipComputationConfig {
  bool computeVisibility = false;
  std::optional<AccessibilityConfig> accessibility;
};

/// Accessibility ownership expressions and the facts they own.
struct AccessibilityOwnershipExpressions final : OwnershipExpressionStore {
  AccessibilityOwnershipExpressions(
      const AccessibilityConfig& config,
      Id startingId)
      : OwnershipExpressionStore(Usets(config.firstExpression()), startingId) {}

  OwnershipKind kind() const noexcept override {
    return OwnershipKind::Accessibility;
  }
};

/// Translates direct visibility ownership using the directory ACL rules and
/// source-path lookup of `config`. Returns owned accessibility expressions
/// for the same facts.
///
/// For example, with the rules `alpha: [A]` and `bravo: [B1, B2]`, a fact
/// owned by `alpha/a.cpp` or `bravo/b.cpp` is readable by a caller in `A`,
/// `B1` or `B2`. A source unit under no rule makes its facts public. A unit
/// that is not a file is ignored: it lets no one read the facts it owns.
///
/// Translation caches results locally and never mutates visibility owners.
AccessibilityOwnershipExpressions translateVisibilityOwnership(
    const VisibilityOwnershipExpressions& visibility,
    const AccessibilityConfig& config);

} // namespace facebook::glean::rts
