/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 * All rights reserved.
 *
 * This source code is licensed under the BSD-style license found in the
 * LICENSE file in the root directory of this source tree.
 */

// The enum, alias and struct blocks below are verbatim from the test.h the
// SIDL C firmware generator emits for gencode_sidl_c/test.sidl; only the
// runtime includes and descriptors around them are left out. The BUCK file
// in fbcode/glean/lang/clang/tests gives the command that regenerates it.
// gencode_sidl_c_in_cpp holds the same header, included from C++.

#pragma once

// The regression indexer runs with no system headers, so the fixed-width
// types <stdint.h> would provide are declared here.
typedef unsigned char uint8_t;
typedef int int32_t;
typedef unsigned long long uint64_t;

#ifdef __cplusplus
extern "C" {
#endif

// --- Enum: glean_sidl_firmware_DeviceState ---
// Storage is the SIDL-declared base type (fixed width) so the field size
// matches the other backends and the serialized descriptor; the named constants
// live in the companion `enum` for readability.

/* Glean {"idl":"sidl","file":"fbcode/glean/lang/clang/tests/regression/gencode_sidl_c/test.sidl","name":"DeviceState","kind":"enum","line":11,"column":0,"endLine":14,"endColumn":1} */
enum glean_sidl_firmware_DeviceState {
    /* Glean {"idl":"sidl","file":"fbcode/glean/lang/clang/tests/regression/gencode_sidl_c/test.sidl","name":"Off","generated_name":"GLEAN_SIDL_FIRMWARE_DeviceState_Off","kind":"enumerator","line":12,"column":2,"endLine":12,"endColumn":9} */
    GLEAN_SIDL_FIRMWARE_DeviceState_Off = 0,
    /* Glean {"idl":"sidl","file":"fbcode/glean/lang/clang/tests/regression/gencode_sidl_c/test.sidl","name":"On","generated_name":"GLEAN_SIDL_FIRMWARE_DeviceState_On","kind":"enumerator","line":13,"column":2,"endLine":13,"endColumn":8} */
    GLEAN_SIDL_FIRMWARE_DeviceState_On = 1,
};
typedef uint8_t glean_sidl_firmware_DeviceState_t;

// --- Type aliases ---
/* Glean {"idl":"sidl","file":"fbcode/glean/lang/clang/tests/regression/gencode_sidl_c/test.sidl","name":"Timestamp","kind":"alias","line":16,"column":0,"endLine":16,"endColumn":25} */
typedef uint64_t glean_sidl_firmware_Timestamp_t;

// --- Struct: SensorSample ---

/* Glean {"idl":"sidl","file":"fbcode/glean/lang/clang/tests/regression/gencode_sidl_c/test.sidl","name":"SensorSample","kind":"struct","line":18,"column":0,"endLine":22,"endColumn":1} */
typedef struct glean_sidl_firmware_SensorSample_t {
    int32_t sensorId;
    float value;
    glean_sidl_firmware_DeviceState_t state;
} glean_sidl_firmware_SensorSample_t;

#ifdef __cplusplus
}
#endif
