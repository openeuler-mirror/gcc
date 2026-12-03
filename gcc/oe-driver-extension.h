/* SPDX-License-Identifier: GPL-3.0-or-later  */
#ifndef GCC_OE_DRIVER_EXTENSION_H
#define GCC_OE_DRIVER_EXTENSION_H
extern bool kad_driver_frontend_compatible (const char *);
extern bool kad_driver_check_context (int);
extern int kad_driver_make_context (const void *, unsigned);
extern void kad_driver_release_context ();
extern void kad_driver_set_inheritance (bool);
/* Borrow the driver's final, live option/input view.  These private GCC
   callbacks are consumed by the host bridge, never by the installer.  */
struct switchstr;
struct cl_option_handlers;
struct oe_driver_plan;
struct oe_driver_view
{
  const switchstr *switches;
  int switch_count, input_count;
  bool preprocess, user_specs;
  cl_option_handlers *handlers;
  bool (*matches) (const char *, const char *, int);
  char *(*find_program) (const char *);
  void (*set_environment) (const char *);
  const char *(*input_language) (int);
  const char *(*link_argument) (int);
  bool (*lto_plugin) ();
};
extern void oe_capture_target_request (const switchstr *, int);
extern const char *oe_partition_argument (int);
extern bool oe_prepare_invocation (const oe_driver_view &, int *,
				    oe_driver_plan *);
#endif
