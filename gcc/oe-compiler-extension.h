/* GCC-matched optional compiler extension interface.
   SPDX-License-Identifier: GPL-3.0-or-later  */
#ifndef GCC_OE_COMPILER_EXTENSION_H
#define GCC_OE_COMPILER_EXTENSION_H
#define OE_EXTENSION_SECTION ".oe.compiler.extension"
#define OE_EXTENSION_WORDS { 1, BUILDING_GCC_MAJOR, BUILDING_GCC_MINOR, \
  BUILDING_GCC_PATCHLEVEL, OE_EXTENSION_CRC, OE_EXTENSION_BYTES }
class opt_pass;
struct cl_decoded_option;
struct cl_option_handlers;
struct oe_extension_layout
{
  unsigned size, major, minor, patch, options, option_bytes, decoded_bytes;
  unsigned layout_crc, layout_bytes;
};
#define OE_EXTENSION_LAYOUT(T) { sizeof (T), BUILDING_GCC_MAJOR, \
  BUILDING_GCC_MINOR, BUILDING_GCC_PATCHLEVEL, N_OPTS, \
  sizeof (gcc_options), sizeof (cl_decoded_option), OE_EXTENSION_CRC, \
  OE_EXTENSION_BYTES }

/* Effective native output classes supplied to the driver role.  */
enum oe_driver_output
{
  OE_DRIVER_EXEC, OE_DRIVER_OBJECT, OE_DRIVER_SHARED, OE_DRIVER_RELOC,
  OE_DRIVER_ASSEMBLY, OE_DRIVER_PREPROCESS
};
struct oe_driver_facts
{
  cl_decoded_option *options;
  unsigned count, languages, output;
  bool has_lto_plugin, has_bolt_plugin, user_specs, lto_frontend;
  const char *march, *mcpu;
  cl_option_handlers *handlers;
  bool (*compatible_frontend) (const char *);
  char *(*find_program) (const char *);
};
struct oe_driver_plan
{
  char lto[32];
  int partition, context; /* -1 means no default or context.  */
};
typedef bool (*oe_driver_entry) (const oe_extension_layout *,
				 const oe_driver_facts *, oe_driver_plan *);

struct oe_option_executor
{
  bool (*set_default) (unsigned, int, const char *);
  bool (*set_lto_partition) (int);
};
struct oe_frontend_hooks
{
  void (*initialize) ();
  void (*function_options) (bool);
  int (*enter_pass) (const opt_pass *);
  void (*leave_pass) (int);
  bool (*sections) ();
  void (*finish_file) (FILE *);
  unsigned (*write_tu) (unsigned char *, unsigned);
  void *(*read_tu) (const unsigned char *, unsigned, const char *);
  void (*check_decl) (tree, const void *, const char *);
  void (*finish_tu) (void *);
  void (*apply_lto_defaults) ();
};
typedef const oe_frontend_hooks *(*oe_frontend_entry) (
    const oe_extension_layout *, const oe_option_executor *);
extern bool oe_set_lto_partition (int);
extern bool oe_set_native_default (unsigned, int, const char * = NULL);
extern const oe_frontend_hooks *oe_frontend_extension;
extern void oe_load_frontend (bool);
const unsigned KAD_TU_MARKER = 0x4b;
/* Separate the checked variant from both native bytecode and old controlled
   objects without a producer layout.  The native minor is still encoded.  */
const int KAD_TU_MINOR_BASE = -0x4000;
const unsigned KAD_TU_MAX = 816;
#endif
