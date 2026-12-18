/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 * All rights reserved.
 *
 * This source code is licensed under the BSD-style license found in the
 * LICENSE file in the root directory of this source tree.
 */

#pragma once

#include "glean/rts/ownership.h"
#include "glean/rts/ownership/uset.h"

#include <string>
#include <string_view>
#include <vector>

namespace facebook {
namespace glean {
namespace rts {

/// Entry mapping a directory to a list of ACL group UsetIds.
/// All groups at the same directory level are ORed together.
struct ACLConfigEntry {
  std::string directory;
  std::vector<UsetId> groupUsetIds;
};

/// A directory prefix and the alternative accessibility group units it allows.
/// A path matches a rule when it equals the prefix or starts with prefix + "/".
/// All directory rules matching a path must be satisfied.
struct DirectoryACLRule {
  std::string directory;
  std::vector<UnitId> groups;
};

/// The directory rules of a database, with trailing separators normalized and
/// sorted to find the rules matching a source path.
class DirectoryACLRules {
 public:
  explicit DirectoryACLRules(std::vector<DirectoryACLRule> rules);

  /// The groups of every rule whose directory contains `path`, innermost
  /// directory first. A caller must satisfy all of them, so nothing relies
  /// on that order.
  std::vector<std::vector<UnitId>> match(std::string_view path) const;

 private:
  std::vector<DirectoryACLRule> rules_;
};

/// Per-file ACL assignment: a visibility source unit and its matching
/// directory rules. Each inner list contains the ACL group IDs
/// allowed by one rule (OR); the outer list contains all matching rules (AND).
struct UnitACLAssignment {
  UnitId unitId;
  std::vector<std::vector<UsetId>> levels;
};

/// The AND of `disjunctions`, each the OR of its members:
/// allOfAnyOf(usets, {{A, B}, {C}}) means (A OR B) AND C. With no
/// disjunctions this is AND(), which is true; an empty one makes it OR().
UsetId allOfAnyOf(
    Usets& usets,
    const std::vector<std::vector<UsetId>>& disjunctions);

/// Augment computed ownership with ACL constraints.
///
/// For each assignment, combine alternative groups with OR and matching rules
/// with AND. Add these constraints to each fact whose owner contains the
/// assignment's visibility unit.
///
/// @param ownership  The computed ownership (modified in-place)
/// @param assignments  Visibility source units and their matched ACL rules
void augmentOwnershipWithACL(
    ComputedOwnership& ownership,
    const std::vector<UnitACLAssignment>& assignments);

} // namespace rts
} // namespace glean
} // namespace facebook
