# Copyright (c) Meta Platforms, Inc. and affiliates.
# All rights reserved.
#
# This source code is licensed under the BSD-style license found in the
# LICENSE file in the root directory of this source tree.

# flake8: noqa

import builtins
from builtins import len as length


def describe(value: object) -> builtins.str:
    return builtins.str(value)


def size(values: list[int]) -> int:
    return length(values) + len(values)
