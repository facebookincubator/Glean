/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 * All rights reserved.
 *
 * This source code is licensed under the BSD-style license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "glean/rts/ownership/accessibility.h"

#include <gtest/gtest.h>
#include <map>
#include <set>
#include <stdexcept>

namespace facebook::glean::rts {
namespace {

bool allows(
    const Usets& expressions,
    const Uset& expression,
    const std::set<UnitId>& groups) {
  bool any = false;
  bool all = true;
  expression.exp.set.foreach([&](UsetId member) {
    const auto* child = expressions.lookupById(member);
    const bool allowed =
        child ? allows(expressions, *child, groups) : groups.count(member) > 0;
    any = any || allowed;
    all = all && allowed;
  });
  return expression.exp.op == Or ? any : all;
}

class AccessibilityOwnershipTest : public testing::Test {
 protected:
  static constexpr UnitId kAlpha = 0;
  static constexpr UnitId kNested = 1;
  static constexpr UnitId kBravo = 104;
  static constexpr Id kStartingId = Id::fromWord(2000);

  std::map<UnitId, std::string> paths{
      {1, "alpha/a.cpp"},
      {2, "alpha/nested/n.cpp"},
      {3, "bravo/b.cpp"},
      {4, "public/p.cpp"},
      {5, "denied/d.cpp"}};
  std::map<UnitId, size_t> resolutions;

  SourcePathLookup lookup() {
    return [this](UnitId unit) -> folly::Optional<std::string> {
      ++resolutions[unit];
      const auto path = paths.find(unit);
      return path == paths.end() ? folly::none
                                 : folly::Optional<std::string>(path->second);
    };
  }

  AccessibilityConfig withRules(DirectoryACLRules rules) {
    return AccessibilityConfig(kBravo + 1, std::move(rules), lookup());
  }

  AccessibilityConfig config = withRules(
      {{"alpha", {kAlpha}},
       {"alpha/nested", {kNested}},
       {"bravo", {kBravo}},
       {"denied", {}}});

  AccessibilityOwnershipExpressions translate(
      const std::set<UnitId>& units,
      const AccessibilityConfig& translation) {
    VisibilityOwnershipExpressions visibility{Usets{1000}, kStartingId};
    auto* source = visibility.expressions.add(SetU32::from(units), 1);
    visibility.factOwners.dense.push_back(source);
    return translateVisibilityOwnership(visibility, translation);
  }

  AccessibilityOwnershipExpressions translate(const std::set<UnitId>& units) {
    return translate(units, config);
  }

  bool allowed(
      const AccessibilityOwnershipExpressions& ownership,
      const std::set<UnitId>& groups) {
    return allows(
        ownership.expressions, *ownership.factOwners.dense.front(), groups);
  }
};

TEST_F(AccessibilityOwnershipTest, SourcePathsContributeAlternativeOwners) {
  const auto ownership = translate({1, 3});
  const auto* owner = ownership.factOwners.dense.front();

  EXPECT_FALSE(allowed(ownership, {}));
  EXPECT_TRUE(allowed(ownership, {kAlpha}));
  EXPECT_TRUE(allowed(ownership, {kBravo}));
  // Each path's OR of groups is flattened into the fact's OR.
  EXPECT_EQ(owner->exp.op, Or);
  EXPECT_EQ(SetU32::to(owner->exp.set), (std::set<UsetId>{kAlpha, kBravo}));
}

TEST_F(
    AccessibilityOwnershipTest,
    NestedRulesRemainAConjunctionWithinAlternatives) {
  const auto ownership = translate({2, 3});

  EXPECT_FALSE(allowed(ownership, {kAlpha}));
  EXPECT_FALSE(allowed(ownership, {kNested}));
  EXPECT_TRUE(allowed(ownership, {kAlpha, kNested}));
  EXPECT_TRUE(allowed(ownership, {kBravo}));
}

TEST_F(AccessibilityOwnershipTest, DeniedNestedPathDoesNotLeaveAnAndNode) {
  const auto ownership =
      translate({1, 2}, withRules({{"alpha", {kAlpha}}, {"alpha/nested", {}}}));

  // (alpha AND inaccessible) OR alpha is the existing owner of alpha.
  const auto* owner = ownership.factOwners.dense.front();
  EXPECT_EQ(SetU32::to(owner->exp.set), std::set<UsetId>{kAlpha});
  EXPECT_TRUE(owner->promoted());
  EXPECT_EQ(ownership.expressions.size(), 2); // alpha and inaccessible
}

TEST_F(AccessibilityOwnershipTest, MergingKeepsAConjunctionAsOneAlternative) {
  VisibilityOwnershipExpressions visibility{Usets{1000}, kStartingId};
  auto& sources = visibility.expressions;
  visibility.factOwners.dense = {
      sources.add(SetU32::from({2, 5}), 1),
      sources.add(SetU32::from({3}), 1),
      sources.add(SetU32::from({2, 3}), 1),
      sources.add(SetU32::from({4}), 1)};
  auto ownership = translateVisibilityOwnership(visibility, config);
  auto& sets = ownership.expressions;
  const auto& owners = ownership.factOwners.dense;
  auto* merged = sets.merge(owners[0], owners[1]);
  EXPECT_EQ(merged, owners[2]);
  EXPECT_FALSE(allows(sets, *merged, {kAlpha}));
  EXPECT_TRUE(allows(sets, *merged, {kAlpha, kNested}));
  EXPECT_TRUE(allows(sets, *merged, {kBravo}));
  EXPECT_EQ(sets.merge(merged, owners[3]), owners[3]);
}

TEST_F(AccessibilityOwnershipTest, PublicSourceMakesTheWholeFactPublic) {
  const auto ownership = translate({1, 2, 4, 5});
  const auto* owner = ownership.factOwners.dense.front();

  EXPECT_TRUE(allowed(ownership, {}));
  EXPECT_EQ(owner->exp.op, And);
  EXPECT_TRUE(owner->exp.set.empty());
}

TEST_F(AccessibilityOwnershipTest, InaccessibleSourceRetainsARealOwner) {
  const auto ownership = translate({5});
  const auto* owner = ownership.factOwners.dense.front();

  ASSERT_NE(owner, nullptr);
  EXPECT_EQ(owner->exp.op, Or);
  EXPECT_TRUE(owner->exp.set.empty());
  EXPECT_FALSE(allowed(ownership, {kAlpha, kNested, kBravo}));
}

TEST_F(AccessibilityOwnershipTest, DeniedSourceAddsNoAlternative) {
  const auto ownership = translate({1, 5});
  const auto* owner = ownership.factOwners.dense.front();

  EXPECT_TRUE(allowed(ownership, {kAlpha}));
  EXPECT_FALSE(allowed(ownership, {}));
  EXPECT_EQ(SetU32::to(owner->exp.set), std::set<UsetId>{kAlpha});
}

TEST_F(AccessibilityOwnershipTest, PreservesFactMappingsAndReusesExpressions) {
  VisibilityOwnershipExpressions visibility{Usets{1000}, kStartingId};
  constexpr auto baseFactId = Id::lowest().toWord();
  auto* shared =
      visibility.expressions.add(SetU32::from(std::set<UnitId>{1, 3}), 3);
  auto* nested =
      visibility.expressions.add(SetU32::from(std::set<UnitId>{1, 2}), 1);
  visibility.factOwners.dense = {shared, nullptr, shared, nested};
  visibility.factOwners.sparse = {{baseFactId, shared}};

  const auto accessibility = translateVisibilityOwnership(visibility, config);
  auto* translated = accessibility.factOwners.dense.front();
  const std::vector<Uset*> expectedDense{
      translated, nullptr, translated, accessibility.factOwners.dense.back()};
  const folly::F14FastMap<uint64_t, Uset*> expectedSparse{
      {baseFactId, translated}};
  const std::map<UnitId, size_t> expectedResolutions{{1, 1}, {2, 1}, {3, 1}};

  EXPECT_EQ(accessibility.factOwners.startingId, kStartingId);
  EXPECT_EQ(accessibility.factOwners.dense, expectedDense);
  EXPECT_EQ(accessibility.factOwners.sparse, expectedSparse);
  EXPECT_EQ(resolutions, expectedResolutions);
  EXPECT_EQ(translated->refs, 3);
  EXPECT_FALSE(translated->promoted());
  EXPECT_EQ(shared->link(), nullptr);
  EXPECT_EQ(nested->link(), nullptr);
  EXPECT_EQ(SetU32::to(shared->exp.set), (std::set<UnitId>{1, 3}));
}

TEST_F(AccessibilityOwnershipTest, UnitThatIsNotAFileIsIgnored) {
  EXPECT_FALSE(allowed(translate({999}), {kAlpha, kNested, kBravo}));
  const auto ownership = translate({1, 999});
  EXPECT_TRUE(allowed(ownership, {kAlpha}));
  EXPECT_FALSE(allowed(ownership, {}));
}

TEST_F(AccessibilityOwnershipTest, ConfigurationRequiresSourcePathLookup) {
  EXPECT_THROW(AccessibilityConfig(kBravo + 1, {}, {}), std::runtime_error);
}

TEST_F(AccessibilityOwnershipTest, RejectsADirectOwnerThatIsNotAnOr) {
  VisibilityOwnershipExpressions visibility{Usets{1000}, kStartingId};
  visibility.factOwners.dense.push_back(visibility.expressions.add(
      std::make_unique<Uset>(SetU32::from({1, 3}), And, 1)));
  EXPECT_THROW(
      translateVisibilityOwnership(visibility, config), std::runtime_error);
}

TEST_F(AccessibilityOwnershipTest, NoGroupsStillDistinguishesPublicAndDenied) {
  const AccessibilityConfig noGroups(0, {{"denied", {}}}, lookup());
  EXPECT_FALSE(allowed(translate({5}, noGroups), {}));
  EXPECT_TRUE(allowed(translate({4, 5}, noGroups), {}));
}

TEST_F(AccessibilityOwnershipTest, WithoutRulesEveryFileIsPublic) {
  const auto noRules = withRules({});
  EXPECT_TRUE(allowed(translate({1, 5}, noRules), {}));
  EXPECT_TRUE(allowed(translate({1, 999}, noRules), {}));
  EXPECT_FALSE(allowed(translate({999}, noRules), {}));
}

TEST_F(AccessibilityOwnershipTest, RejectsInvalidAccessibilityConfiguration) {
  EXPECT_THROW(withRules({{"invalid", {kBravo + 1}}}), std::runtime_error);
  EXPECT_THROW(
      AccessibilityConfig(SPECIAL_USET, {}, lookup()), std::runtime_error);
}

TEST_F(AccessibilityOwnershipTest, GroupsMayKeepTheirBaseIds) {
  constexpr UnitId kBaseGroup = 7;
  const auto ownership = translate({1}, withRules({{"alpha", {kBaseGroup}}}));

  EXPECT_FALSE(allowed(ownership, {kAlpha}));
  EXPECT_TRUE(allowed(ownership, {kBaseGroup}));
}

TEST_F(AccessibilityOwnershipTest, EmptyFactMappingsRemainEmpty) {
  const VisibilityOwnershipExpressions visibility{Usets{1000}, kStartingId};

  const auto accessibility = translateVisibilityOwnership(visibility, config);

  EXPECT_EQ(accessibility.factOwners.startingId, kStartingId);
  EXPECT_TRUE(accessibility.factOwners.dense.empty());
  EXPECT_TRUE(accessibility.factOwners.sparse.empty());
  EXPECT_TRUE(resolutions.empty());
}

} // namespace
} // namespace facebook::glean::rts
