/* GCC4OE optional provider bootstrap v1.  Private provider state stays in
   the provider process handle.  SPDX-License-Identifier: GPL-3.0-or-later  */
#ifndef GCC_OE_PROVIDER_H
#define GCC_OE_PROVIDER_H
#include <stdint.h>
#ifdef __cplusplus
extern "C" {
#endif
enum oe_provider_status { OE_PROVIDER_OK = 0, OE_PROVIDER_UNAVAILABLE = 17 };
enum oe_provider_open_flags {
  OE_PROVIDER_PIN = 1, OE_PROVIDER_CONTEXT = 2, OE_PROVIDER_REQUIRED = 4
};
enum oe_provider_role { OE_PROVIDER_DRIVER = 1, OE_PROVIDER_FRONTEND = 2 };

/* The host owns the native compiler descriptor.  It remains live while the
   provider validates it.  Other pointers are borrowed until release.  The
   provider returns an authenticated selection, with immutable read-only
   reference and lease descriptors for subprocesses.  An ordinary no-action
   provider may return -1 for both.  Pinning must not map an optimization
   role.  Inherited opens validate the issuing provider and generation.  */
struct oe_provider_api_v1
{
  uint32_t size, version;
  const char *identity;
  uint32_t (*open) (const void *compiler, const char *generation, int inherited,
		    uint32_t flags, void **session);
  uint32_t (*describe) (void *session, int *reference, int *lease);
  uint32_t (*extension) (void *session, uint32_t role, void **entry);
  uint32_t (*lookup) (void *session, const char *name, void **entry);
  void (*release) (void *session);
};
typedef const struct oe_provider_api_v1 *(*oe_provider_entry_v1) (void);
#ifdef __cplusplus
}
#endif
#endif
