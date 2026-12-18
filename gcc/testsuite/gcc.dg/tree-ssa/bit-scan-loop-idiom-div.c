/* Exercise the prerequisite shift recognition on GCC 12.  */
/* { dg-do compile } */
/* { dg-require-effective-target clz } */
/* { dg-options "-O3 -fbit-scan-loop-idiom -fdump-tree-optimized" } */

int
clz_div (unsigned value)
{
  int count = 32;
  while (value != 0)
    {
      value /= 2;
      count--;
    }
  return count;
}

/* { dg-final { scan-tree-dump-times "__builtin_clz|\\.CLZ" 1 "optimized" } } */
