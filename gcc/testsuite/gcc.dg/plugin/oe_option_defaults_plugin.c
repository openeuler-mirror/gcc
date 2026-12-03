/* Exercise the host option executor after GCC has processed user options.  */
#include "gcc-plugin.h"
#include "plugin-version.h"
#include "opts.h"
#include "flags.h"
#include "diagnostic-core.h"
#include "oe-compiler-extension.h"

int plugin_is_GPL_compatible;

static void
check_defaults (void *, void *data)
{
  const char *test = static_cast<const char *> (data);
  if (!strcmp (test, "invalid"))
    {
      if (oe_set_native_default (OPT_fipa_ra, 2))
	error ("invalid option value accepted");
      return;
    }
  if (!strcmp (test, "ipa-on") || !strcmp (test, "ipa-off"))
    {
      int expected = !strcmp (test, "ipa-on");
      if (!oe_set_native_default (OPT_fipa_ra, 1) || flag_ipa_ra != expected)
	error ("incorrect IPA register allocation default");
      return;
    }

  const struct { opt_code child, parent; } groups[] = {
    { OPT_finline_memcmp_small_equality, OPT_finline_memcmp },
    { OPT_finline_memcmp_prefix, OPT_finline_memcmp },
    { OPT_ftree_constant_byte_range_cursor, OPT_ftree_constant_byte_range },
    { OPT_ftree_immutable_loop_specialization_cursor,
      OPT_ftree_immutable_loop_specialization },
    { OPT_fipa_value_specialization_clone_budget, OPT_fipa_value_specialization },
    { OPT_fipa_value_specialization_loop, OPT_fipa_value_specialization },
    { OPT_fipa_value_specialization_shared_loop, OPT_fipa_value_specialization },
    { OPT_fipa_value_specialization_cold, OPT_fipa_value_specialization },
    { OPT_fipa_value_specialization_helper_expansion, OPT_fipa_value_specialization }
  };
  for (const auto &group : groups)
    {
      const int *value = (const int *) option_flag_var (group.child,
							&global_options);
      bool owned = (*(int *) option_flag_var (group.child, &global_options_set)
		    || *(int *) option_flag_var (group.parent, &global_options_set));
      int old = *value;
      if (!oe_set_native_default (group.child, !old)
	  || *value != (owned ? old : !old))
	error ("incorrect native default for %qs", cl_options[group.child].opt_text);
    }

  const struct { opt_code id; const char **text; bool string_set; } align[] = {
    { OPT_falign_functions, &str_align_functions,
      OPTION_SET_P (str_align_functions) != NULL },
    { OPT_falign_jumps, &str_align_jumps, OPTION_SET_P (str_align_jumps) != NULL },
    { OPT_falign_labels, &str_align_labels, OPTION_SET_P (str_align_labels) != NULL },
    { OPT_falign_loops, &str_align_loops, OPTION_SET_P (str_align_loops) != NULL }
  };
  for (const auto &option : align)
    {
      char buffer[] = "32";
      const char *old = *option.text;
      bool owned = option.string_set
		   || *(int *) option_flag_var (option.id, &global_options_set);
      if (!oe_set_native_default (option.id, 1, buffer))
	error ("valid alignment rejected");
      else if (owned && *option.text != old)
	error ("explicit alignment changed");
      else if (!owned)
	{
	  buffer[0] = '6';
	  if (!*option.text || strcmp (*option.text, "32"))
	    error ("alignment did not retain the supplied value");
	}
    }
}

int
plugin_init (plugin_name_args *info, plugin_gcc_version *version)
{
  if (!plugin_default_version_check (version, &gcc_version))
    return 1;
  const char *test = info->argc ? info->argv[0].key : "groups";
  register_callback (info->base_name, PLUGIN_START_UNIT, check_defaults,
		     const_cast<char *> (test));
  return 0;
}
