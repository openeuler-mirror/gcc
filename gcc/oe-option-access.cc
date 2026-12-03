/* Native writes cross a checked host interface even for a GCC-matched DSO.
   SPDX-License-Identifier: GPL-3.0-or-later  */
#include "config.h"
#include "system.h"
#include "coretypes.h"
#include "tm.h"
#include "flags.h"
#include "target.h"
#include "opts.h"
#include "tree.h"
#include "langhooks.h"
#include "toplev.h"
#include "diagnostic-core.h"
#include "oe-compiler-extension.h"

extern bool kad_native_leaf_option (unsigned);
extern bool kad_native_parent_set (unsigned, const gcc_options *, unsigned);

namespace
{
bool
has_option (unsigned id)
{
  for (unsigned i = 0; i < save_decoded_options_count; ++i)
    if (!save_decoded_options[i].errors && save_decoded_options[i].opt_index == id)
      return true;
  return false;
}

/* Only audited controls are writable.  Other native optimizations and
   options such as plugins, instrumentation and output stay read-only.  */
int
maximum (unsigned id)
{
  if (kad_native_leaf_option (id))
    return 1;
  switch (id)
    {
    case OPT_falign_functions:
    case OPT_ffunction_sections:
    case OPT_fdata_sections:
    case OPT_fpreserve_vect_idioms:
    case OPT_flim_after_jam:
    case OPT_ftree_loop_invariant_split:
    case OPT_fipa_array_load_inline:
    case OPT_fcomponent_type_flow:
    case OPT_funsafe_dynamic_cast_cache:
    case OPT_finline_memcmp:
    case OPT_ftree_constant_byte_range:
    case OPT_ftree_immutable_loop_specialization:
    case OPT_fipa_value_specialization:
    case OPT_ftree_static_byte_cfg:
    case OPT_ftree_bitset_store_coalescing:
    case OPT_ftree_phiprop_disjoint_stores:
    case OPT_fbit_scan_loop_idiom:
    case OPT_fdebruijn_clz:
    case OPT_ftree_replacement_index_prefetch:
    case OPT_finline_memcmp_small_equality:
    case OPT_finline_memcmp_prefix:
    case OPT_ftree_constant_byte_range_cursor:
    case OPT_ftree_immutable_loop_specialization_cursor:
    case OPT_fipa_value_specialization_clone_budget:
    case OPT_fipa_value_specialization_loop:
    case OPT_fipa_value_specialization_shared_loop:
    case OPT_fipa_value_specialization_cold:
    case OPT_fipa_value_specialization_helper_expansion:
    case OPT_fifcvt_allow_complicated_cmps:
    case OPT_fif_conversion_gimple:
    case OPT_fipa_ra:
    case OPT_falign_jumps:
    case OPT_falign_labels:
    case OPT_falign_loops:
#ifdef AARCH64_ABI_DEFAULT
    case OPT_mmul_widen128:
#endif
      return 1;
    case OPT__param_ifcvt_allow_register_renaming_:
      return 2;
    case OPT__param_early_inlining_insns_:
    case OPT__param_max_inline_insns_auto_:
    case OPT__param_inline_unit_growth_:
    case OPT__param_max_inline_insns_single_:
    case OPT__param_max_inline_insns_small_:
    case OPT__param_max_inline_insns_size_:
    case OPT__param_max_inline_insns_recursive_:
    case OPT__param_max_inline_insns_recursive_auto_:
    case OPT__param_large_function_insns_:
    case OPT__param_large_function_growth_:
    case OPT__param_large_unit_insns_:
    case OPT__param_ipa_cp_eval_threshold_:
    case OPT__param_ipa_cp_unit_growth_:
    case OPT__param_ipa_cp_large_unit_insns_:
      return 65536;
    default:
      return -1;
    }
}

/* GCC common option handlers can establish effective explicit values without
   setting a direct bit for the derived option.  Match those native sources.  */
bool
bundle_owns (unsigned id)
{
  if ((id == OPT__param_max_inline_insns_single_
       || id == OPT__param_max_inline_insns_auto_) && has_option (OPT_finline_limit_))
    return true;
  if (flag_auto_bolt && (id == OPT_ffunction_sections || id == OPT_fipa_ra
			 || id == OPT_falign_labels || id == OPT_falign_loops
			 || id == OPT_falign_jumps))
    return true;
  if (!(cl_options[id].flags & CL_PARAMS) && id != OPT_fif_conversion_gimple)
    return false;
  if (id == OPT__param_ifcvt_allow_register_renaming_
      || id == OPT__param_max_inline_insns_small_ || id == OPT__param_max_inline_insns_size_
      || id == OPT__param_ipa_cp_large_unit_insns_)
    return false;
  return has_option (OPT_fcfgo_profile_generate)
	 || has_option (OPT_fcfgo_profile_generate_)
	 || has_option (OPT_fcfgo_profile_use) || has_option (OPT_fcfgo_profile_use_);
}

bool
valid_alignment (const char *text)
{
  if (!text)
    return true;
  if (strnlen (text, 32) == 32)
    return false;
  for (const char *p = text;;)
    {
      char *end;
      if (!ISDIGIT (*p) || strtoul (p, &end, 10) > 65536)
	return false;
      if (!*end)
	break;
      if (*end != ':')
	return false;
      p = end + 1;
    }
  auto_vec<unsigned> values;
  return parse_and_check_align_values (text, NULL, values, false, UNKNOWN_LOCATION);
}

/* Honor the native IPA-RA restrictions in process_options and
   control_options_for_live_patching, including in later callbacks.  */
bool
ipa_ra_allowed_p ()
{
  HOST_WIDE_INT size, start;
  parse_and_check_patch_area (flag_patchable_function_entry, false,
			      &size, &start);
  return (!profile_flag && !size && !flag_live_patching
	  && targetm.have_prologue () && targetm.have_epilogue ());
}

/* Option nodes and later callbacks may retain the string after the caller
   reuses its buffer.  Store one owned copy of each distinct alignment.  */
const char *
save_alignment (const char *text)
{
  if (!text)
    return NULL;
  static hash_table<free_string_hash> strings (13);
  const char **slot = strings.find_slot (text, INSERT);
  if (!*slot)
    *slot = xstrdup (text);
  return *slot;
}
}

bool
oe_set_native_default (unsigned id, int value, const char *alignment)
{
  if (id >= cl_options_count)
    {
      error ("unknown native optimization option number %u", id);
      return false;
    }
  {
    const cl_option &o = cl_options[id];
    int limit = maximum (id);
    if (limit < 0 || o.cl_disabled || o.alias_target != N_OPTS
	|| o.var_type != CLVC_INTEGER || o.cl_host_wide_int
	|| o.flag_var_offset == (unsigned short)-1 || value < 0 || value > limit
	|| (o.range_min >= 0 && value < o.range_min)
	|| (o.range_max >= 0 && value > o.range_max))
      goto bad;
    const char **string_value = NULL;
    bool string_set = false;
    switch (id)
      {
      case OPT_falign_functions:
	string_set = OPTION_SET_P (str_align_functions);
	string_value = &str_align_functions;
	break;
      case OPT_falign_jumps:
	string_set = OPTION_SET_P (str_align_jumps);
	string_value = &str_align_jumps;
	break;
      case OPT_falign_loops:
	string_set = OPTION_SET_P (str_align_loops);
	string_value = &str_align_loops;
	break;
      case OPT_falign_labels:
	string_set = OPTION_SET_P (str_align_labels);
	string_value = &str_align_labels;
	break;
      default:
	break;
      }
    if ((!string_value && alignment) || !valid_alignment (alignment))
      goto bad;
    if (string_set || *(const int *) option_flag_var (id, &global_options_set)
	|| kad_native_parent_set (id, &global_options_set,
				  lang_hooks.option_lang_mask ())
	|| bundle_owns (id)
	|| (id == OPT_fipa_ra && value && !ipa_ra_allowed_p ()))
      return true;
    set_option (&global_options, NULL, id, value, NULL, DK_UNSPECIFIED,
		UNKNOWN_LOCATION, NULL);
    if (string_value)
      *string_value = save_alignment (alignment);
    return true;
  }
bad:
  error ("rejected native optimization default for %qs", cl_options[id].opt_text);
  return false;
}

bool
oe_set_lto_partition (int partition)
{
  if (flag_wpa && !OPTION_SET_P (flag_lto_partition)
      && (partition == LTO_PARTITION_ONE || partition == LTO_PARTITION_BALANCED
	  || partition == LTO_PARTITION_1TO1 || partition == LTO_PARTITION_MAX))
    {
      flag_lto_partition = static_cast<decltype (flag_lto_partition)> (partition);
      return true;
    }
  error ("rejected native LTO partition default");
  return false;
}
