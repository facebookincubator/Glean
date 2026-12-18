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

#include <initializer_list>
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

/// `members` combined by `op`. An AND holds when all of its members hold,
/// and an OR when any one does, so an empty AND always holds and an empty OR
/// never does.
template <SetOp op, typename T>
struct Combination {
  Combination() = default;
  /* implicit */ Combination(std::initializer_list<T> members)
      : members(members) {}

  bool operator==(const Combination&) const = default;

  std::vector<T> members;
};

template <typename T>
using Conjunction = Combination<And, T>;

template <typename T>
using Disjunction = Combination<Or, T>;

/// A directory prefix and the accessibility group units it allows.
/// A path matches a rule when it equals the prefix or starts with prefix + "/".
struct DirectoryACLRule {
  std::string directory;
  Disjunction<UnitId> groups;
};

/// The directory rules of a database, with trailing separators normalized and
/// sorted to find the rules matching a source path.
class DirectoryACLRules {
 public:
  explicit DirectoryACLRules(std::vector<DirectoryACLRule> rules);

  /// The rules of every directory that contains `path`.
  Conjunction<Disjunction<UnitId>> match(std::string_view path) const;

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

/// The expression for `conjunction`, built in `usets`.
UsetId allOfAnyOf(
    Usets& usets,
    const Conjunction<Disjunction<UsetId>>& conjunction);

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
