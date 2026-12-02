/* Native BOLT must preserve the helpers of an already protected executable.
   SPDX-License-Identifier: GPL-3.0-or-later  */
#ifndef GCC_BOLT_GUARD_PRESERVATION_H
#define GCC_BOLT_GUARD_PRESERVATION_H

#ifdef __ELF__
#include <elf.h>
#endif

struct bolt_guard_span
{
  off_t offset, length;
  uint64_t flags;
  bool zero_fill;
};
struct bolt_guard_map
{
  std::map<std::string, bolt_guard_span> spans;
  off_t file_size = 0;
  unsigned index = 0;
  bool invalid = true;
  int fd;
  explicit bolt_guard_map (const std::string &);
  ~bolt_guard_map () { if (fd >= 0) close (fd); }
  bolt_guard_map (const bolt_guard_map &) = delete;
  bolt_guard_map &operator= (const bolt_guard_map &) = delete;
};

/* simple-object supplies the ordered section names.  For the protected
   native ELF64 format also distinguish zero-fill from file-backed bytes.  */
static int
bolt_guard_section (void *data, const char *name, off_t offset, off_t length)
{
  auto &g = *static_cast<bolt_guard_map *> (data);
  ++g.index;
  if (strncmp (name, ".kad.guard.", 11) || !name[11])
    return 1;
  g.invalid = true;
#ifdef __ELF__
  Elf64_Ehdr eh;
  Elf64_Shdr sh;
  if (pread (g.fd, &eh, sizeof eh, 0) != sizeof eh
      || eh.e_ident[EI_CLASS] != ELFCLASS64 || eh.e_shentsize != sizeof sh
      || eh.e_shoff > (uint64_t) g.file_size
      || (uint64_t) (g.file_size - eh.e_shoff) / sizeof sh <= g.index
      || pread (g.fd, &sh, sizeof sh, eh.e_shoff + g.index * sizeof sh) != sizeof sh
      || sh.sh_offset != (uint64_t) offset || sh.sh_size != (uint64_t) length
      || (sh.sh_type != SHT_PROGBITS && sh.sh_type != SHT_NOBITS))
    return 0;
  bool zero_fill = sh.sh_type == SHT_NOBITS;
  if (length < 0 || (!zero_fill && (offset < 0 || offset > g.file_size
				    || length > g.file_size - offset)))
    return 0;
  g.invalid = !g.spans.emplace (name, bolt_guard_span {offset, length, sh.sh_flags,
						      zero_fill}).second;
#endif
  return !g.invalid;
}

bolt_guard_map::bolt_guard_map (const std::string &path)
  : fd (open (path.c_str (), O_RDONLY | O_CLOEXEC))
{
  struct stat st;
  if (fd < 0 || fstat (fd, &st) || !S_ISREG (st.st_mode))
    return;
  file_size = st.st_size;
  const char *failure;
  int err;
  auto object = simple_object_start_read (fd, 0, NULL, &failure, &err);
  if (object)
    {
      invalid = false;
      failure = simple_object_find_sections (object, bolt_guard_section, this, &err);
      simple_object_release_read (object);
      invalid |= failure != NULL;
    }
}

static bool
bolt_guards_match (const bolt_guard_map &before, const bolt_guard_map &after)
{
  if (before.invalid || after.invalid || before.spans.size () != after.spans.size ())
    return false;
  for (const auto &section : before.spans)
    {
      auto found = after.spans.find (section.first);
      const bolt_guard_span &s = section.second;
      if (found == after.spans.end () || s.length != found->second.length
	  || s.flags != found->second.flags || s.zero_fill != found->second.zero_fill)
	return false;
      for (off_t at = 0; !s.zero_fill && at < s.length;)
	{
	  char a[4096], b[sizeof a];
	  size_t count = std::min<off_t> (sizeof a, s.length - at);
	  if (pread (before.fd, a, count, s.offset + at) != (ssize_t)count
	      || pread (after.fd, b, count, found->second.offset + at) != (ssize_t)count
	      || memcmp (a, b, count))
	    return false;
	  at += count;
	}
    }
  return true;
}

static const char *
bolt_preserve_guard (const bolt_guard_map &original, const std::string &options,
		     std::string &command)
{
  if (original.invalid)
    return "cannot inspect optimizer input sections";
  if (!original.spans.empty ())
    {
      std::istringstream tokens (options);
      std::string token;
      while (tokens >> token)
	{
	  size_t first = token.find_first_not_of ('-');
	  if (first != std::string::npos
	      && token.compare (first, 10, "skip-funcs") == 0
	      && (token.size () == first + 10 || token[first + 10] == '='))
	    return "explicit optimizer selection conflicts with required input preservation";
	}
      command += " -skip-funcs=__kad_guard_.+";
    }
  return NULL;
}
/* Keep both side products for users of the native optimizer.  Do not move
   the original out of the way while copying rewritten bytes.  */
static bool
bolt_publish_guarded (const bolt_guard_map &original, const std::string &path,
		      const std::string &rewritten)
{
  if (!bolt_guards_match (original, bolt_guard_map (rewritten)))
    return false;
  const std::string incoming = path + ".publish." + std::to_string (getpid ());
  const std::string backup = path + ".orig";
  if (link (rewritten.c_str (), incoming.c_str ()))
    return false;
  bool ok = !link (path.c_str (), backup.c_str ());
  if (!ok && errno == EEXIST)
    ok = !link (path.c_str (), (backup + "." + std::to_string (getpid ())).c_str ());
  if (ok)
    ok = !rename (incoming.c_str (), path.c_str ());
  if (!ok)
    unlink (incoming.c_str ());
  return ok;
}
#endif
