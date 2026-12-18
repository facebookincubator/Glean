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

namespace facebook {
namespace glean {
namespace rts {

SetExpr<Usets::MutableEliasFanoList> Uset::toEliasFano(UsetId max) const {
  return {exp.op, exp.set.toEliasFano(max)};
}

UsetId Usets::make(SetOp op, const std::vector<UsetId>& members) {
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

  return intern(std::make_unique<Uset>(SetU32::from(normalized), op, 1));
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
