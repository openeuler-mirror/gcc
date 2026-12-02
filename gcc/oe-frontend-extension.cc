/* SPDX-License-Identifier: GPL-3.0-or-later  */
#include "config.h"
#include "system.h"
#include "coretypes.h"
#include "tm.h"
#include "flags.h"
#include "opts.h"
#include "diagnostic-core.h"
#include "kad-compatibility.h"
#include "kad-install.h"
#include "bversion.h"
#include "oe-compiler-extension.h"
#include "oe-extension-layout.h"
#if defined (__linux__)
__attribute__ ((used, section (OE_EXTENSION_SECTION)))
static const uint32_t kad_frontend_file_abi[] = OE_EXTENSION_WORDS;
#endif

/* Exported by cc1/cc1plus/f951/lto1 themselves, so Core can verify the actual
   mapped executable and the frontend/LTO phase without a compiler hash.  */
extern "C"
{
  __attribute__ ((visibility (
      "default"))) Kad14CompilerAttachV1 kad_oe_compiler_abi_descriptor_v1
      = kad_native_compiler_abi (KAD14_COMPILER_FRONTEND);
}
extern "C" __attribute__ ((visibility ("default")))
const Kad14CompilerAttachV1 *
kad_oe_compiler_abi_v1 ()
{
  kad_oe_compiler_abi_descriptor_v1.phase = in_lto_p || flag_ltrans || flag_wpa
						? KAD14_COMPILER_LTO
						: KAD14_COMPILER_FRONTEND;
  return &kad_oe_compiler_abi_descriptor_v1;
}


const oe_frontend_hooks *oe_frontend_extension;

void
oe_load_frontend (bool required)
{
  if (oe_frontend_extension)
    return;
  bool inherited = flag_kad_install_fd >= 0 || flag_kad_context_fd >= 0
		   || flag_kad_generation;
  if (!required && (!inherited || (flag_kad_mode && flag_kad_context_fd < 0)))
    return;
  if (kad_install_open (kad_oe_compiler_abi_v1 (), flag_kad_generation,
			flag_kad_install_fd, flag_kad_context_fd >= 0,
			false, required) <= 0)
    {
      if ((required || inherited) && !seen_error ())
	error ("controlled compiler input requires an installed component");
      return;
    }
  auto entry = kad_function_pointer<oe_frontend_entry> (
      kad_install_extension (2, required || inherited));
  if (!entry)
    return;
  const oe_extension_layout layout = OE_EXTENSION_LAYOUT (oe_frontend_hooks);
  static const oe_option_executor executor
    = { oe_set_native_default, oe_set_lto_partition };
  const oe_frontend_hooks *h = entry (&layout, &executor);
  if (!h || !h->initialize || !h->function_options || !h->enter_pass
      || !h->leave_pass || !h->sections || !h->finish_file || !h->write_tu
      || !h->read_tu || !h->check_decl || !h->finish_tu || !h->apply_lto_defaults)
    {
      error ("incompatible installed frontend extension");
      return;
    }
  oe_frontend_extension = h;
  h->initialize ();
}
