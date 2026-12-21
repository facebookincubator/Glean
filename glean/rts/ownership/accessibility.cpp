/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 * All rights reserved.
 *
 * This source code is licensed under the BSD-style license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "glean/rts/ownership/accessibility.h"
#include "glean/rts/error.h"
#include "glean/rts/ownership/acl.h"

namespace facebook::glean::rts {

AccessibilityConfig::AccessibilityConfig(
    UsetId firstExpression,
    DirectoryACLRules rules,
    SourcePathLookup sourcePath)
    : firstExpression_(firstExpression),
      rules_(std::move(rules)),
      sourcePath_(std::move(sourcePath)) {
  if (firstExpression_ >= SPECIAL_USET) {
    error("accessibility ID range exhausted");
  }
  if (!sourcePath_) {
    error("source-path lookup is required");
  }
  for (const auto& [directory, clauses] : rules_.byDirectory()) {
    for (const auto& groups : clauses.members) {
      for (const auto group : groups.members) {
        if (group >= firstExpression_) {
          error("invalid ACL group {} for '{}'", group, directory);
        }
      }
    }
  }
}

folly::Optional<Conjunction<Disjunction<UnitId>>> AccessibilityConfig::rulesFor(
    UnitId unit) const {
  const auto path = sourcePath_(unit);
  if (!path) {
    return folly::none;
  }
  return rules_.match(*path);
}

namespace {

/// Resolve each source unit once and translate each distinct owner once,
/// even when a dense fact and a base fact share it.
class Translator {
 public:
  Translator(const AccessibilityConfig& config, Usets& expressions)
      : config_(config), expressions_(expressions) {}

  /// The accessibility owner of facts whose direct visibility owner is
  /// `source`: a flat OR of the source units owning them, as
  /// VisibilityOwnershipExpressions holds. A caller can read such a fact
  /// through any of those units. Each call is for one more fact, so it adds
  /// a reference to the owner. Throws for any other kind of owner rather
  /// than read it as an OR, which could let more callers read the fact.
  Uset* translate(const Uset& source) {
    if (source.exp.op != Or) {
      error("direct visibility owners must be ORs of source units");
    }
    auto [it, inserted] = translationCache_.try_emplace(&source);
    if (inserted) {
      std::vector<UsetId> members;
      source.exp.set.foreach(
          [&](UnitId unit) { members.push_back(accessForUnit(unit)); });
      it->second = expressions_.addOr(members);
    }
    expressions_.use(it->second);
    return it->second;
  }

 private:
  /// Who can read a fact owned by source unit `unit`: allOfAnyOf() of the
  /// rules covering its file, which is AND() for a file under no rule. A
  /// unit that is not a file gives OR(), which adds nothing to an OR.
  UsetId accessForUnit(UnitId unit) {
    auto [it, inserted] = unitCache_.try_emplace(unit);
    if (inserted) {
      const auto rules = config_.rulesFor(unit);
      it->second =
          rules ? allOfAnyOf(expressions_, *rules) : expressions_.anyOf({});
    }
    return it->second;
  }

  const AccessibilityConfig& config_;
  Usets& expressions_;
  /// The expression for each source unit, from accessForUnit().
  folly::F14FastMap<UnitId, UsetId> unitCache_;
  /// The translated owner of each source owner, from translate().
  folly::F14FastMap<const Uset*, Uset*> translationCache_;
};

} // namespace

AccessibilityOwnershipExpressions translateVisibilityOwnership(
    const VisibilityOwnershipExpressions& visibility,
    const AccessibilityConfig& config) {
  const auto& sources = visibility.factOwners;
  AccessibilityOwnershipExpressions accessibility{config, sources.startingId};
  Translator translator(config, accessibility.expressions);
  auto& owners = accessibility.factOwners;
  owners.dense.reserve(sources.dense.size());
  for (const auto* expression : sources.dense) {
    owners.dense.push_back(
        expression ? translator.translate(*expression) : nullptr);
  }
  owners.sparse.reserve(sources.sparse.size());
  for (const auto& [id, expression] : sources.sparse) {
    owners.sparse.emplace(id, translator.translate(*expression));
  }
  return accessibility;
}

} // namespace facebook::glean::rts
