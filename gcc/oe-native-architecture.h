/* Optional discovery is native AArch64 only; controlled inputs remain checked.
   SPDX-License-Identifier: GPL-3.0-or-later  */
#ifndef GCC_OE_NATIVE_ARCHITECTURE_H
#define GCC_OE_NATIVE_ARCHITECTURE_H
#include "oe-sealed-context.h"
static inline bool
oe_native_discovery_supported ()
{
#if defined (__aarch64__) && defined (AARCH64_ABI_DEFAULT) \
    && !defined (CROSS_DIRECTORY_STRUCTURE) && defined (HAVE_KAD_SEALED_CONTEXT)
  return sizeof (void *) == 8 && POINTER_SIZE == 64 && LONG_TYPE_SIZE == 64
	 && !BYTES_BIG_ENDIAN;
#else
  return false;
#endif
}
#endif
