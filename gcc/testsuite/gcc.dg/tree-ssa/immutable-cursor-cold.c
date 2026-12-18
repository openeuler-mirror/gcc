/* { dg-do run } */
/* { dg-options "-O2 -ftree-immutable-loop-specialization-cursor -fdump-tree-cursor-thread-details" } */

/* Both copies have cursor specialization enabled.  Only cursor_plain is
   cold, so the pass should still specialize cursor_enabled.  */
extern unsigned cursor_plain (const unsigned char *) __attribute__ ((cold));
#include "immutable-cursor-options.h"

/* { dg-final { scan-tree-dump "Function cursor_enabled" "cursor-thread1" } } */
/* { dg-final { scan-tree-dump "Immutable cursor CFG changed: yes" "cursor-thread1" } } */
/* { dg-final { scan-tree-dump-not "Function cursor_plain" "cursor-thread1" } } */
