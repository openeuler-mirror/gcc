/* SPDX-License-Identifier: GPL-3.0-or-later  */
#ifndef GCC_KAD_INSTALL_H
#define GCC_KAD_INSTALL_H
/* KAD compatibility shims implemented by the generic provider bootstrap.  */
#include "bversion.h"
#include "kad-compatibility.h"

/* The executable roles advertise one native ABI, with the phase set by the
   caller.  This identifies semantics without binding a compiler image.  */
constexpr Kad14CompilerAttachV1
kad_native_compiler_abi (uint32_t phase)
{
  return { sizeof (Kad14CompilerAttachV1), 1, KAD14_COMPILER_OE, phase,
	   BUILDING_GCC_MAJOR, BUILDING_GCC_MINOR, BUILDING_GCC_PATCHLEVEL,
	   KAD14_CONTROLLED_FORMAT_ABI, sizeof (void *), sizeof (long),
	   __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__, 0, {} };
}
extern int kad_install_open (const Kad14CompilerAttachV1 *, const char *, int,
			     bool inherited_context = false,
			     bool pin_only = false,
			     bool require_compatible = false);
extern bool kad_install_valid_generation (const char *);
extern bool kad_install_active ();
extern void *kad_install_extension (unsigned, bool);
extern void kad_install_decline ();
extern bool kad_install_customer ();
extern void *kad_install_symbol (const char *, bool required = true);
extern int kad_install_transport_fd ();
extern void kad_install_set_inheritance (bool);
/* Match the conversion used by the standard plugin loader, without a
   conditionally-supported object-pointer/function-pointer cast.  */
template <typename Function>
inline Function
kad_function_pointer (void *address)
{
  union
  {
    void *object;
    Function function;
  } value;
  value.object = address;
  return value.function;
}
/* The inverse view preserves the actual entry address used for same-image
   validation and borrowed ABI entry fields; it does not resolve a new symbol.
 */
template <typename Function>
inline void *
kad_object_pointer (Function address)
{
  union
  {
    void *object;
    Function function;
  } value;
  value.function = address;
  return value.object;
}
#endif
