/* SPDX-License-Identifier: GPL-3.0-or-later
   Thin process transport for the optional native driver/Core bridge.  */
#include "config.h"
#define INCLUDE_STRING
#include "system.h"
#include "coretypes.h"
#include "tm.h"
#include "opts.h"
#include "opts-jobserver.h"
#include "oe-native-architecture.h"
#include "bversion.h"
#include "oe-compiler-extension.h"
#include "oe-extension-layout.h"
#include "diagnostic-core.h"
#include "oe-driver-extension.h"
#include "kad-install.h"
#include "kad-compatibility.h"
#include "simple-object.h"

/* This descriptor belongs to the current native driver executable.  It is
   an ABI statement, never a factory image digest or customer registration.  */
#ifndef KAD_EMBEDDED_DRIVER
extern "C" __attribute__ ((visibility ("default")))
const Kad14CompilerAttachV1 kad_oe_compiler_abi_descriptor_v1
    = kad_native_compiler_abi (KAD14_COMPILER_DRIVER);
extern "C" __attribute__ ((visibility ("default")))
const Kad14CompilerAttachV1 *
kad_oe_compiler_abi_v1 ()
{
  return &kad_oe_compiler_abi_descriptor_v1;
}
static const Kad14CompilerAttachV1 *const driver_abi
  = &kad_oe_compiler_abi_descriptor_v1;
#else
static const Kad14CompilerAttachV1 *const driver_abi = NULL;
#endif

bool
kad_driver_frontend_compatible (const char *path)
{
#if defined (__linux__)
  if (!path)
    return false;
  int fd = open (path, O_RDONLY | O_CLOEXEC | O_NONBLOCK);
  if (fd < 0)
    return false;
  struct stat st;
  const char *message;
  int err;
  simple_object_read *object
      = fstat (fd, &st) == 0 && S_ISREG (st.st_mode)
	    ? simple_object_start_read (fd, 0, NULL, &message, &err)
	    : NULL;
  const uint32_t expected[] = OE_EXTENSION_WORDS;
  uint32_t actual[ARRAY_SIZE (expected)];
  off_t offset, length;
  bool compatible
      = object
	&& simple_object_find_section (object, OE_EXTENSION_SECTION,
				       &offset, &length, &message, &err)
	&& offset >= 0 && length == static_cast<off_t> (sizeof actual)
	&& pread (fd, actual, sizeof actual, offset)
	   == static_cast<ssize_t> (sizeof actual)
	&& !memcmp (actual, expected, sizeof actual);
  if (object)
    simple_object_release_read (object);
  close (fd);
  return compatible;
#else
  (void)path;
  return false;
#endif
}

namespace
{
int context_fd = -1;
int borrowed_context_fd = -1;
}

bool
kad_driver_valid_context_fd (int fd)
{
#if defined (HAVE_KAD_SEALED_CONTEXT)
  struct stat st;
  int flags = fcntl (fd, F_GETFL);
  int seals = fcntl (fd, F_GET_SEALS);
  const int required = F_SEAL_WRITE | F_SEAL_GROW | F_SEAL_SHRINK | F_SEAL_SEAL;
  if (fd >= 3 && flags >= 0 && (flags & O_ACCMODE) == O_RDONLY && seals >= 0
      && (seals & required) == required && fstat (fd, &st) == 0
      && S_ISREG (st.st_mode) && st.st_size > 0 && st.st_size <= 4096)
    return true;
#else
  (void)fd;
#endif
  error_at (UNKNOWN_LOCATION, "invalid inherited compiler invocation context");
  return false;
}

bool
kad_driver_check_context (int fd)
{
  borrowed_context_fd = fd;
  if (!kad_driver_valid_context_fd (fd))
    return false;
#if defined (__linux__) && defined (ENABLE_PLUGIN)
  if (!kad_install_active ())
    {
      error_at (UNKNOWN_LOCATION,
		"inherited invocation context requires its driver component");
      return false;
    }
  typedef int32_t (*context_check_fn) (int32_t);
  context_check_fn check = kad_function_pointer<context_check_fn> (
      kad_install_symbol ("kad_oe_context_check_v5"));
  if (!check)
    {
      error_at (UNKNOWN_LOCATION,
		"incompatible inherited invocation context ABI");
      return false;
    }
  int status = check (fd);
  if (status)
    {
      error_at (UNKNOWN_LOCATION,
		"inherited compiler invocation context rejected (%d)", status);
      return false;
    }
  return true;
#else
  error_at (UNKNOWN_LOCATION,
	    "inherited compiler invocation context is unsupported");
  return false;
#endif
}

void
kad_driver_release_context ()
{
  if (context_fd >= 0)
    close (context_fd);
  context_fd = -1;
}

int
kad_driver_make_context (const void *bytes, unsigned length)
{
  if (!bytes || !length || length > 4096 || context_fd >= 0)
    {
      error_at (UNKNOWN_LOCATION, "invalid compiler invocation context");
      return -1;
    }
#if defined (HAVE_KAD_SEALED_CONTEXT)
  int writer = syscall (SYS_memfd_create, "", MFD_CLOEXEC | MFD_ALLOW_SEALING);
  if (writer < 0)
    {
      error_at (UNKNOWN_LOCATION,
		"cannot create compiler invocation context: %s",
		xstrerror (errno));
      return -1;
    }
  const unsigned char *p = (const unsigned char *)bytes;
  unsigned written = 0;
  while (written != length)
    {
      ssize_t n = write (writer, p + written, length - written);
      if (n > 0)
	written += n;
      else if (n < 0 && errno == EINTR)
	continue;
      else
	{
	  int saved_errno = errno;
	  close (writer);
	  error_at (UNKNOWN_LOCATION,
		    "cannot write compiler invocation context: %s",
		    xstrerror (saved_errno));
	  return -1;
	}
    }
  if (fcntl (writer, F_ADD_SEALS,
	     F_SEAL_WRITE | F_SEAL_GROW | F_SEAL_SHRINK | F_SEAL_SEAL)
      < 0)
    {
      int saved_errno = errno;
      close (writer);
      error_at (UNKNOWN_LOCATION, "cannot seal compiler invocation context: %s",
		xstrerror (saved_errno));
      return -1;
    }
  char name[64];
  snprintf (name, sizeof name, "/proc/self/fd/%d", writer);
  int reader = open (name, O_RDONLY | O_CLOEXEC);
  int saved_errno = errno;
  close (writer);
  if (reader < 0)
    {
      error_at (UNKNOWN_LOCATION,
		"cannot reopen compiler invocation context: %s",
		xstrerror (saved_errno));
      return -1;
    }
  /* Never occupy stdin/stdout/stderr: child launchers may redirect them.
     Keep CLOEXEC until launching a child that consumes the context.  */
  int inherited = fcntl (reader, F_DUPFD_CLOEXEC, 3);
  saved_errno = errno;
  close (reader);
  if (inherited < 0)
    {
      error_at (UNKNOWN_LOCATION,
		"cannot inherit compiler invocation context: %s",
		xstrerror (saved_errno));
      return -1;
    }
  reader = inherited;
  context_fd = reader;
  return reader;
#else
  error_at (UNKNOWN_LOCATION, "compiler invocation context is unsupported");
  return -1;
#endif
}

void
kad_driver_set_inheritance (bool inherit)
{
#if defined (HAVE_KAD_SEALED_CONTEXT)
  const int descriptors[] = { context_fd, borrowed_context_fd };
  for (int fd : descriptors)
    if (fd >= 3 && fcntl (fd, F_SETFD, inherit ? 0 : FD_CLOEXEC) < 0)
      fatal_error (UNKNOWN_LOCATION,
		   "cannot set compiler context inheritance: %m");
#else
  (void)inherit;
#endif
}

static const char *oe_requested_march;
static const char *oe_requested_mcpu;

/* Joined arguments in the live switch table were already canonicalized by
   the native decoder.  PART1 omits the leading dash.  */
static const char *
oe_switch_argument (const char *part1, size_t option)
{
  const char *spelling = cl_options[option].opt_text + 1;
  return startswith (part1, spelling) ? part1 + strlen (spelling) : NULL;
}

/* Preserve native request facts after configure defaults, before self specs
   replace native with host-specific options (including march -> mcpu).
   Keep the last live value of each canonical switch independently.  */
void
oe_capture_target_request (const switchstr *switches, int n_switches)
{
  oe_requested_march = oe_requested_mcpu = NULL;
#if defined (AARCH64_ABI_DEFAULT)
  if (!oe_native_discovery_supported ())
    return;
  for (int i = 0; i < n_switches; ++i)
    if (!(switches[i].live_cond & (SWITCH_IGNORE | SWITCH_IGNORE_PERMANENTLY)))
      {
	const char *part1 = switches[i].part1;
	if (const char *arch = oe_switch_argument (part1, OPT_march_))
	  oe_requested_march = arch;
	else if (const char *cpu = oe_switch_argument (part1, OPT_mcpu_))
	  oe_requested_mcpu = cpu;
      }
#endif
}

const char *
oe_partition_argument (int value)
{
  switch (value)
    {
    case LTO_PARTITION_NONE: return "none";
    case LTO_PARTITION_ONE: return "one";
    case LTO_PARTITION_BALANCED: return "balanced";
    case LTO_PARTITION_1TO1: return "1to1";
    case LTO_PARTITION_MAX: return "max";
    default: return NULL;
    }
}

static bool
valid_plan (const oe_driver_plan &plan, const oe_driver_facts &facts)
{
  if (!memchr (plan.lto, 0, sizeof plan.lto)
      || (plan.context != -1 && (plan.context != context_fd
				|| !kad_driver_valid_context_fd (plan.context)))
      || (plan.partition != -1 && !oe_partition_argument (plan.partition)))
    return false;
  if (!plan.lto[0] && plan.partition == -1)
    return true;
  if (plan.context < 3 || !facts.has_lto_plugin
      || (facts.output != OE_DRIVER_EXEC && facts.output != OE_DRIVER_OBJECT))
    return false;
  if (plan.lto[0] && strcmp (plan.lto, "auto") && strcmp (plan.lto, "jobserver"))
    {
      char *end;
      long jobs = strtol (plan.lto, &end, 10);
      if (plan.lto[0] < '1' || plan.lto[0] > '9' || *end || jobs <= 0 || jobs > INT_MAX)
	return false;
    }
  bool explicit_lto = false;
  for (unsigned i = 1; i < facts.count; ++i)
    {
      const auto &o = facts.options[i];
      switch (o.opt_index)
	{
	case OPT_flto:
	case OPT_flto_:
	  explicit_lto = o.opt_index == OPT_flto_ || o.value;
	  if (!explicit_lto || plan.lto[0])
	    return false;
	  break;
	case OPT_flto_partition_:
	  if (plan.partition >= 0)
	    return false;
	  break;
	case OPT_fuse_linker_plugin:
	  if (!o.value)
	    return false;
	  break;
	default: break;
	}
    }
  return plan.lto[0] || explicit_lto;
}

bool
oe_prepare_invocation (const oe_driver_view &view, int *install_fd,
			oe_driver_plan *plan)
{
  const switchstr *switches = view.switches;
  int n_switches = view.switch_count;

  /* Find the internal controls before collecting optional policy facts.
     Specs may have removed a switch since the native decoder set its global
     field.  Use the live canonical switches to preserve that choice.  */
  const bool can_discover = oe_native_discovery_supported () && driver_abi;
  bool automatic_off = false;
  int inherited = -1, installed_reference = -1;
  const char *generation = NULL;
  for (int i = 0; i < n_switches; ++i)
    {
      if (switches[i].live_cond & SWITCH_IGNORE)
	continue;
      const char *part1 = switches[i].part1;
      if (const char *fd = oe_switch_argument (part1, OPT_fkad_context_fd_))
	inherited = *fd ? integral_argument (fd) : 0;
      else if (const char *fd = oe_switch_argument (part1, OPT_fkad_install_fd_))
	installed_reference = *fd ? integral_argument (fd) : 0;
      else if (const char *value
		 = oe_switch_argument (part1, OPT_fkad_generation_))
	generation = value;
      else if (const char *mode = oe_switch_argument (part1, OPT_fkad_))
	automatic_off = !strcmp (mode, "off");
    }
  if (!kad_install_valid_generation (generation))
    {
      error_at (UNKNOWN_LOCATION, "invalid installed component generation");
      return false;
    }
  /* Provenance from controlled inputs is checked separately by the consumer.  */
  if (!can_discover && inherited < 0 && installed_reference < 0 && !generation)
    return false;

  /* Snapshot the native jobserver before optional descriptors can occupy a
     closed pipe number.  Do not modify it before passing an installed lease.  */
  jobserver_info component_jobserver;
  const bool pin_only = automatic_off && inherited < 0;
  if (kad_install_open (driver_abi, generation,
			installed_reference, inherited >= 0, pin_only) <= 0)
    return false;

  /* A pure link may discover LTO in an archive without an explicit -flto.
     Never hand its selected lto1 private descriptors on a mismatched SDK.  */
  bool only_link_inputs = view.input_count > 0;
  for (int i = 0; only_link_inputs && i < view.input_count; ++i)
    only_link_inputs = !view.input_language (i);
  if (only_link_inputs && view.lto_plugin ())
    {
      char *path = view.find_program ("lto1");
      bool compatible = kad_driver_frontend_compatible (path);
      free (path);
      if (!compatible)
	{
	  if (inherited >= 0 || installed_reference >= 0 || generation)
	    error ("incompatible LTO frontend for inherited compiler context");
	  kad_install_decline ();
	  return false;
	}
    }

  const auto pass_install_reference = [&] ()
    {
      if (!component_jobserver.is_active
	  && !component_jobserver.skipped_makeflags.empty ())
	view.set_environment (xstrdup (component_jobserver.skipped_makeflags.c_str ()));
      *install_fd = kad_install_transport_fd ();
      return *install_fd >= 3 || (!plan->lto[0] && plan->partition == -1
				 && plan->context < 0 && inherited < 0);
    };
  if (inherited >= 0 || automatic_off)
    {
      /* A derived gcc inherits the same context.  A bad descriptor cannot
	 request a replacement.  */
      return (inherited < 0 || kad_driver_check_context (inherited))
	     && pass_install_reference ();
    }

  auto entry = kad_function_pointer<oe_driver_entry> (
      kad_install_extension (1, generation || installed_reference >= 0));
  if (!entry)
    return false;

  /* Reapply native pruning across the surviving switches introduced by
     different specs.  Collect facts only once a component can consume them.  */
  auto_vec<const char *> args;
  args.safe_push ("gcc");
  for (int i = 0; i < n_switches; ++i)
    if (!(switches[i].live_cond & SWITCH_IGNORE))
      {
	args.safe_push (concat ("-", switches[i].part1, NULL));
	if (switches[i].args)
	  for (const char **p = switches[i].args; *p; ++p)
	    args.safe_push (*p);
      }
  struct cl_decoded_option *options;
  unsigned count;
  const unsigned fact_mask = CL_DRIVER | CL_COMMON | CL_TARGET;
  decode_cmdline_options_to_array (args.length (), args.address (), fact_mask,
				   &options, &count);
  oe_driver_facts facts = {};
  facts.options = options;
  facts.count = count;
  for (int i = 0; i < view.input_count; ++i)
    if (const char *lang = view.input_language (i))
      {
	if (!strcmp (lang, "@c") || !strcmp (lang, "@cpp-output"))
	  facts.languages |= 1;
	else if (!strcmp (lang, "@c++") || !strcmp (lang, "@c++-cpp-output"))
	  facts.languages |= 2;
	else if (!strcmp (lang, "@f77") || !strcmp (lang, "@f77-cpp-input")
		 || !strcmp (lang, "@f95") || !strcmp (lang, "@f95-cpp-input"))
	  facts.languages |= 8;
	else
	  {
	    facts.languages |= 4;
	    facts.lto_frontend |= !strcmp (lang, "@lto");
	  }
      }
  if (view.matches ("c", "c" + 1, 0))
    facts.output = OE_DRIVER_OBJECT;
  if (view.matches ("shared", "shared" + 6, 0))
    facts.output = OE_DRIVER_SHARED;
  if (view.matches ("r", "r" + 1, 0))
    facts.output = OE_DRIVER_RELOC;
  /* -Wl, and -Xlinker have already been split into native linker inputs;
     they are not retained in switches.  Preserve the non-executable boundary
     for explicit forwarded output modes too, without changing linker argv.  */
  for (int i = 0; i < view.input_count; ++i)
    if (const char *arg = view.link_argument (i))
      {
	if (!strcmp (arg, "-shared") || !strcmp (arg, "--shared"))
	  facts.output = OE_DRIVER_SHARED;
	else if (!strcmp (arg, "-r") || !strcmp (arg, "--relocatable"))
	  facts.output = OE_DRIVER_RELOC;
      }
  if (view.matches ("S", "S" + 1, 0))
    facts.output = OE_DRIVER_ASSEMBLY;
  if (view.preprocess || view.matches ("M", "M" + 1, 0)
      || view.matches ("MM", "MM" + 2, 0))
    facts.output = OE_DRIVER_PREPROCESS;

  facts.has_lto_plugin = view.lto_plugin ();
  facts.has_bolt_plugin = false;
  facts.user_specs = view.user_specs;
  facts.march = oe_requested_march;
  facts.mcpu = oe_requested_mcpu;
  facts.compatible_frontend = kad_driver_frontend_compatible;
  facts.find_program = view.find_program;
  facts.handlers = view.handlers;
  const oe_extension_layout layout = OE_EXTENSION_LAYOUT (oe_driver_facts);
  bool attached = entry (&layout, &facts, plan);
  bool valid = !attached || valid_plan (*plan, facts);
  free (options);
  if (!attached || seen_error ())
    {
      if ((generation || installed_reference >= 0) && !seen_error ())
	error ("installed compiler extension is incompatible with the invocation");
      return false;
    }
  if (!valid)
    {
      error ("invalid installed driver extension response");
      return false;
    }
  return pass_install_reference ();
}
