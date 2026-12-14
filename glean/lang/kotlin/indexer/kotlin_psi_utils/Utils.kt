/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 * All rights reserved.
 *
 * This source code is licensed under the BSD-style license found in the
 * LICENSE file in the root directory of this source tree.
 */

package glean.lang.kotlin.indexer.kotlin_psi_utils

import org.jetbrains.kotlin.builtins.KotlinBuiltIns
import org.jetbrains.kotlin.com.intellij.psi.PsiElement
import org.jetbrains.kotlin.descriptors.DeclarationDescriptorWithSource
import org.jetbrains.kotlin.descriptors.TypeParameterDescriptor
import org.jetbrains.kotlin.name.Name
import org.jetbrains.kotlin.resolve.DescriptorUtils
import org.jetbrains.kotlin.resolve.source.getPsi
import org.jetbrains.kotlin.types.KotlinType

private val FBSOURCE = "^/.*[/-]fbsource/".toRegex()

private val NOISE = "^[0-9]+-[0-9]+/".toRegex()

private val RE_NOISE = "^/re_cwd/".toRegex()

// Reimplementation of java-alpha indexer Utils.java path normalizer
fun normalizePath(path: String): String {
  val m1 = FBSOURCE.replaceFirst(path, "")
  val m2 = NOISE.replaceFirst(m1, "")
  return RE_NOISE.replaceFirst(m2, "")
}

// Copy of the compiler's `org.jetbrains.kotlin.js.descriptorUtils.nameIfStandardType`, which Kotlin
// 2.4 removed.
internal val KotlinType.nameIfStandardType: Name?
  get() = constructor.declarationDescriptor?.takeIf(KotlinBuiltIns::isBuiltIn)?.name

// Copy of the compiler's `org.jetbrains.kotlin.js.descriptorUtils.getKotlinTypeFqName(false)`,
// which Kotlin 2.5 removed.
internal fun KotlinType.kotlinTypeFqName(): String {
  val declaration =
      requireNotNull(constructor.declarationDescriptor) {
        "declarationDescriptor is null for constructor = $constructor with ${constructor.javaClass}"
      }
  if (declaration is TypeParameterDescriptor) {
    return declaration.upperBounds
        .map { it.kotlinTypeFqName() }
        .filter { it.isNotEmpty() }
        .joinToString("&")
  }
  return DescriptorUtils.getFqName(declaration).asString()
}

// Copy of the compiler's `org.jetbrains.kotlin.backend.jvm.ir.psiElement` for descriptors, which
// Kotlin 2.5 removed.
internal val DeclarationDescriptorWithSource.psiElement: PsiElement?
  get() = source.getPsi()
