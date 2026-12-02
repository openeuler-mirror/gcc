/* SPDX-License-Identifier: GPL-3.0-or-later  */
#pragma once
#include <stdint.h>
#ifdef __cplusplus
extern "C"
{
#endif
/* This producer/consumer ABI guarantees the formal retained native reference.
 * It identifies semantics, never a factory compiler binary.  */
#define KAD14_CONTROLLED_FORMAT_ABI 2
  enum
  {
    KAD14_COMPILER_OE = 0,
    KAD14_COMPILER_GNU = 1
  };
  enum
  {
    KAD14_COMPILER_DRIVER = 0,
    KAD14_COMPILER_FRONTEND = 1,
    KAD14_COMPILER_LTO = 2
  };
  typedef struct Kad14CompilerAttachV1
  {
    uint32_t size, abi_version, family, phase;
    uint32_t gcc_major, gcc_minor, gcc_patch, bridge_abi;
    uint32_t pointer_bytes, long_bytes, little_endian, reserved;
    /* GNU runtime ELF object sizes, in this order: global_options,
     * global_options_set, targetm, integer_types.  OE sets these to zero.  */
    uint64_t objects[4];
  } Kad14CompilerAttachV1;
  /* OE implements this exported, native compiler-side descriptor.  Core checks
   * the current executable mapping, never its whole-file digest.  */
  typedef const Kad14CompilerAttachV1 *(*Kad14OeCompilerAbiV1) (void);
  typedef int32_t (*Kad14CompilerAttachFnV1) (const Kad14CompilerAttachV1 *);
  int32_t kad14_compiler_attach_v1 (const Kad14CompilerAttachV1 *);
#ifdef __cplusplus
}
#endif
