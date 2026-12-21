/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 * All rights reserved.
 *
 * This source code is licensed under the BSD-style license found in the
 * LICENSE file in the root directory of this source tree.
 */

#include "glean/rts/ownership/uset.h"

#include <memory>
#include <set>
#include <variant>

namespace facebook {
namespace glean {
namespace rts {

SetExpr<Usets::MutableEliasFanoList> Uset::toEliasFano(UsetId max) const {
  return {exp.op, exp.set.toEliasFano(max)};
}

std::variant<UsetId, SetExpr<SetU32>> Usets::simplify(
    SetOp op,
    const std::vector<UsetId>& members) const {
  std::set<UsetId> normalized;
  for (const auto member : members) {
    const auto* child = lookupById(member);

    // AND(x, AND()) = x       OR(x, OR()) = x
    // AND(x, OR())  = OR()    OR(x, AND()) = AND()
    if (child && child->isAbsorbingFor(op)) {
      return member;
    }
    if (child && child->isIdentityFor(op)) {
      continue;
    }

    // Flatten matching operators and remove duplicates:
    // OR(a, OR(a, b)) becomes OR(a, b).
    if (child && child->exp.op == op) {
      child->exp.set.foreach([&](UsetId id) { normalized.insert(id); });
    } else {
      normalized.insert(member);
    }
  }

  // AND(x) = OR(x) = x. Reuse an expression's ID; a bare unit needs
  // an expression ID of its own, so store it as OR(unit).
  if (normalized.size() == 1) {
    const auto member = *normalized.begin();
    if (lookupById(member)) {
      return member;
    }
    op = Or;
  }
  return SetExpr<SetU32>{op, SetU32::from(normalized)};
}

UsetId Usets::make(SetOp op, const std::vector<UsetId>& members) {
  auto simplified = simplify(op, members);
  if (const auto* existing = std::get_if<UsetId>(&simplified)) {
    return *existing;
  }
  auto& expression = std::get<SetExpr<SetU32>>(simplified);
  // Promotion holds the only reference.
  return intern(
      std::make_unique<Uset>(std::move(expression.set), expression.op, 0));
}

Uset* Usets::addOr(const std::vector<UsetId>& members) {
  auto simplified = simplify(Or, members);
  if (const auto* existing = std::get_if<UsetId>(&simplified)) {
    return lookupById(*existing);
  }
  auto& expression = std::get<SetExpr<SetU32>>(simplified);
  // The caller takes one reference per fact.
  return add(
      std::make_unique<Uset>(std::move(expression.set), expression.op, 0));
}

std::vector<SetExpr<Usets::MutableEliasFanoList>> Usets::toEliasFano(
    UsetId max) {
  std::vector<SetExpr<Usets::MutableEliasFanoList>> sets(stats.promoted);
  for (auto uset : usets) {
    if (uset->promoted()) {
      VLOG(5) << "exporting: " << uset->id;
      sets[uset->id - firstId] = uset->toEliasFano(max);
    }
  }
  return sets;
}

} // namespace rts
} // namespace glean
} // namespace facebook
