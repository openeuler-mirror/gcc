/* Protected discovery of the configured native optimization provider.
   SPDX-License-Identifier: GPL-3.0-or-later  */
#include "config.h"
#define INCLUDE_DLFCN_H
#define INCLUDE_MEMORY
#include "system.h"
#include "coretypes.h"
#include "diagnostic-core.h"
#include "kad-install.h"
#include "oe-provider.h"
#include "oe-sealed-context.h"

namespace
{
int state, transport = -1, lease = -1;
void *session;
const oe_provider_api_v1 *provider;
#if defined (HAVE_KAD_SEALED_CONTEXT) && defined (ENABLE_PLUGIN)
void *bootstrap;
int bootstrap_fd = -1;
bool
protected_fd (int fd, bool dir)
{
  struct stat s;
  return fstat (fd, &s) == 0 && s.st_uid == 0 && !(s.st_mode & 0022)
	 && (dir ? S_ISDIR (s.st_mode) : S_ISREG (s.st_mode));
}
/* Every parent and final component is checked; ENOENT is optional only at
   the final configuration file, never at a symlink or an unsafe parent.  */
int
protected_file (const char *path, bool optional)
{
  if (!path || path[0] != '/' || strlen (path) >= 4096)
    return -2;
  int dir = open ("/", O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  if (dir < 0 || !protected_fd (dir, true))
    {
      if (dir >= 0)
	close (dir);
      return -2;
    }
  char *copy = xstrdup (path + 1), *part = copy;
  int result = -2;
  while (*part)
    {
      char *slash = strchr (part, '/');
      if (slash)
	*slash = 0;
      if (!*part)
	break;
      /* Native GCC exec prefixes contain bin/../libexec.  Traverse these
	 directory components through the same protected descriptors, rather
	 than realpath-ing past a symlink or skipping a parent ownership check.
	 The final component must still be a regular file.  */
      int fd = openat (dir, part,
		       O_RDONLY | O_NOFOLLOW | O_CLOEXEC
			   | (slash ? O_DIRECTORY : O_NONBLOCK));
      if (fd < 0)
	{
	  if (!slash && optional && errno == ENOENT)
	    result = -1;
	  break;
	}
      if (!protected_fd (fd, slash != NULL))
	{
	  close (fd);
	  break;
	}
      if (!slash)
	{
	  result = fd;
	  break;
	}
      close (dir);
      dir = fd;
      part = slash + 1;
    }
  close (dir);
  free (copy);
  return result;
}
bool
same_image (int fd, void *address, bool executable = true, size_t *available = NULL)
{
  struct stat s;
  if (available)
    *available = 0;
  if (!address || fstat (fd, &s) || !S_ISREG (s.st_mode) || s.st_size <= 0)
    return false;
  /* Compare live VMA identities.  With overlayfs, fstat and mmap may report
     different devices for the same file.  Keep the reference mapped until
     the scan is complete, and hold the dlopen handle throughout.  */
  void *base = mmap (NULL, 1, PROT_READ, MAP_PRIVATE, fd, 0);
  if (base == MAP_FAILED)
    return false;
  auto unmap = [] (void *p) { munmap (p, 1); };
  std::unique_ptr<void, decltype (unmap)> reference (base, unmap);
  auto close_maps = [] (FILE *file) { fclose (file); };
  std::unique_ptr<FILE, decltype (close_maps)> maps
    (fopen ("/proc/self/maps", "r"), close_maps);
  if (!maps)
    return false;
  struct Backing
  {
    unsigned major_dev, minor_dev;
    unsigned long long inode;
  } expected = {}, actual = {};
  const uintptr_t reference_address = (uintptr_t) reference.get ();
  const uintptr_t target_address = (uintptr_t) address;
  char line[8192];
  size_t remaining = 0;
  while (fgets (line, sizeof line, maps.get ()))
    {
      unsigned long long first, last, offset;
      char permissions[5];
      Backing backing;
      if (sscanf (line, "%llx-%llx %4s %llx %x:%x %llu", &first, &last,
		  permissions, &offset, &backing.major_dev, &backing.minor_dev,
		  &backing.inode) != 7 || first >= last)
	return false;
      /* Ignore the optional pathname, including a tail outside this buffer.  */
      if (!strchr (line, '\n'))
	{
	  int ch;
	  do
	    ch = fgetc (maps.get ());
	  while (ch != '\n' && ch != EOF);
	  if (ch == EOF)
	    return false;
	}
      bool ref = first <= reference_address && reference_address < last;
      bool target = first <= target_address && target_address < last;
      if (!ref && !target)
	continue;
      if (!backing.inode
	  || (ref && (expected.inode || permissions[0] != 'r'
		      || first != reference_address || offset))
	  || (target && (actual.inode
			 || (executable ? permissions[2] != 'x'
					: permissions[0] != 'r'))))
	return false;
      if (ref)
	expected = backing;
      if (target)
	{
	  actual = backing;
	  remaining = last - target_address;
	}
      if (expected.inode && actual.inode)
	{
	  if (expected.major_dev != actual.major_dev
	      || expected.minor_dev != actual.minor_dev
	      || expected.inode != actual.inode)
	    return false;
	  if (available)
	    *available = remaining;
	  return true;
	}
    }
  return false;
}
void *
bootstrap_symbol (const char *name, bool executable = true)
{
  dlerror ();
  void *symbol = dlsym (bootstrap, name);
  return !dlerror () && symbol && same_image (bootstrap_fd, symbol, executable)
	     ? symbol
	     : NULL;
}

bool
registration_path (int fd, char *bytes, size_t size)
{
  struct stat st;
  const char header[] = "version=1\nprovider=";
  if (fstat (fd, &st) || st.st_size <= (off_t)sizeof header
      || st.st_size >= (off_t)size
      || pread (fd, bytes, st.st_size, 0) != st.st_size
      || memcmp (bytes, header, sizeof header - 1) || bytes[sizeof header - 1] != '/'
      || bytes[st.st_size - 1] != '\n')
    return false;
  bytes[st.st_size - 1] = 0;
  for (off_t i = sizeof header - 1; i < st.st_size - 1; ++i)
    if ((unsigned char)bytes[i] <= ' ' || bytes[i] == 127)
      return false;
  char *path = bytes + sizeof header - 1;
  if (strstr (path, "/../") || strstr (path, "/./") || strstr (path, "//"))
    return false;
  memmove (bytes, path, strlen (path) + 1);
  return true;
}

bool
valid_api (const oe_provider_api_v1 *api)
{
  size_t readable;
  if (!api || !same_image (bootstrap_fd, (void *)api, false, &readable)
      || readable < sizeof *api || api->size != sizeof *api || api->version != 1
      || !same_image (bootstrap_fd, (void *)api->identity, false, &readable))
    return false;
  const char *end = (const char *)memchr (api->identity, 0, MIN (readable, 64u));
  if (!end || end == api->identity)
    return false;
  for (const char *p = api->identity; p != end; ++p)
    if (!(ISALNUM (*p) || *p == '-' || *p == '_'))
      return false;
  void *entries[] = { kad_object_pointer (api->open), kad_object_pointer (api->describe),
		      kad_object_pointer (api->extension), kad_object_pointer (api->lookup),
		      kad_object_pointer (api->release) };
  for (void *address : entries)
    if (!address || !same_image (bootstrap_fd, address))
      return false;
  return true;
}

#endif
int
reject (const char *stage)
{
  error ("installed optimization provider %qs rejected at %s",
	 provider ? provider->identity : "(registration)", stage);
  return state = -1;
}
}

int
kad_install_open (const Kad14CompilerAttachV1 *compiler, const char *generation,
		  int inherited, bool inherited_context, bool pin_only, bool required)
{
  if (state)
    return state;
  bool obligated = required || generation || inherited >= 0 || inherited_context;
#if defined (HAVE_KAD_SEALED_CONTEXT) && defined (ENABLE_PLUGIN)
  /* Automatic discovery and optional pinning cannot block native work.
     A selected generation, inherited context or controlled LTO input
     must still obtain a verified session.  */
  const auto unavailable = [obligated] (const char *stage)
    {
      if (obligated)
	return reject (stage);
      kad_install_decline ();
      return 0;
    };
  int config = protected_file ("/etc/gcc-optimization-provider.conf", true);
  if (config == -1)
    {
      if (!obligated)
	return 0;
      error ("controlled compiler input requires an installed component");
      return state = -1;
    }
  if (config < 0)
    return unavailable ("registration access");
  char path[4096];
  bool ok = registration_path (config, path, sizeof path);
  close (config);
  if (!ok)
    return unavailable ("registration format");
  bootstrap_fd = protected_file (path, false);
  if (bootstrap_fd < 0)
    return unavailable ("registered provider image");
  char descriptor[64];
  snprintf (descriptor, sizeof descriptor, "/proc/self/fd/%d", bootstrap_fd);
  bootstrap = dlopen (descriptor, RTLD_NOW | RTLD_LOCAL);
  if (!bootstrap || !bootstrap_symbol ("plugin_is_GPL_compatible", false))
    return unavailable ("registered provider declaration");
  auto entry = kad_function_pointer<oe_provider_entry_v1> (
      bootstrap_symbol ("gcc_optimization_provider_v1"));
  if (!entry || !valid_api (provider = entry ()))
    {
      provider = NULL;
      return unavailable ("bootstrap interface");
    }
  unsigned flags = (pin_only ? OE_PROVIDER_PIN : 0)
		   | (inherited_context ? OE_PROVIDER_CONTEXT : 0)
		   | (required ? OE_PROVIDER_REQUIRED : 0);
  unsigned status = provider->open (compiler, generation, inherited, flags, &session);
  if (status || !session || provider->describe (session, &transport, &lease))
    return unavailable ("generation selection");
  if (transport == -1 && lease == -1 && !obligated)
    return state = 1;
  if (transport < 3 || lease < 3 || transport == lease
      || fcntl (transport, F_SETFD, FD_CLOEXEC) < 0
      || fcntl (lease, F_SETFD, FD_CLOEXEC) < 0)
    return unavailable ("child reference");
  return state = 1;
#else
  (void)compiler;
  (void)pin_only;
  if (obligated)
    {
      error ("required optimization provider is unsupported");
      return state = -1;
    }
  return 0;
#endif
}

bool
kad_install_active ()
{
  return state == 1;
}

bool
kad_install_customer ()
{
  return state == 1 && !strcmp (provider->identity, "kad");
}

void
kad_install_decline ()
{
#if defined (HAVE_KAD_SEALED_CONTEXT) && defined (ENABLE_PLUGIN)
  if (session)
    provider->release (session);
  if (bootstrap)
    dlclose (bootstrap);
  if (bootstrap_fd >= 0)
    close (bootstrap_fd);
  provider = NULL;
  session = bootstrap = NULL;
  bootstrap_fd = -1;
#endif
  state = 0;
  transport = lease = -1;
}

int
kad_install_transport_fd ()
{
  return transport;
}

void
kad_install_set_inheritance (bool inherit)
{
  const int descriptors[] = { transport, lease };
#if defined (HAVE_KAD_SEALED_CONTEXT) && defined (ENABLE_PLUGIN)
  for (int fd : descriptors)
    if (fd >= 3 && fcntl (fd, F_SETFD, inherit ? 0 : FD_CLOEXEC) < 0)
      fatal_error (UNKNOWN_LOCATION, "cannot set provider reference inheritance: %m");
#else
  (void)descriptors;
  (void)inherit;
#endif
}

void *
kad_install_extension (unsigned role, bool required)
{
  void *entry = NULL;
  unsigned status = state == 1 ? provider->extension (session, role, &entry)
			       : OE_PROVIDER_UNAVAILABLE;
  if (!status && entry)
    return entry;
  if (status != OE_PROVIDER_UNAVAILABLE || required)
    reject ("role resolution");
  return NULL;
}

void *
kad_install_symbol (const char *name, bool required)
{
  void *entry = NULL;
  unsigned status = state == 1 ? provider->lookup (session, name, &entry)
			       : OE_PROVIDER_UNAVAILABLE;
  if (!status && entry)
    return entry;
  if (status != OE_PROVIDER_UNAVAILABLE || required)
    error ("installed provider service %qs rejected", name);
  return NULL;
}
bool
kad_install_valid_generation (const char *value)
{
  return !value
	 || (strspn (value, "0123456789abcdef") == 64 && !value[64]);
}
