/* Native Linux exposes this transport only when its actual headers provide
   the complete sealed, read-only fd contract.  Other hosts stay native.
   SPDX-License-Identifier: GPL-3.0-or-later  */
#ifndef GCC_OE_SEALED_CONTEXT_H
#define GCC_OE_SEALED_CONTEXT_H
#if defined (__linux__)
#include <fcntl.h>
#include <sys/mman.h>
#include <sys/syscall.h>
#if !defined (MFD_ALLOW_SEALING) && defined (__has_include)
#if __has_include (<linux/memfd.h>)
#include <linux/memfd.h>
#endif
#endif
#if defined (SYS_memfd_create) && defined (MFD_ALLOW_SEALING) && defined (MFD_CLOEXEC) \
    && defined (F_GET_SEALS) && defined (F_ADD_SEALS) && defined (F_SEAL_SEAL) \
    && defined (F_SEAL_WRITE) && defined (F_SEAL_GROW) && defined (F_SEAL_SHRINK) \
    && defined (F_DUPFD_CLOEXEC) && defined (F_SETFD) && defined (FD_CLOEXEC)
#define HAVE_KAD_SEALED_CONTEXT 1
#endif
#endif
#endif
