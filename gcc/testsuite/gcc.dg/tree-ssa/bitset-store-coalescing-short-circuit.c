/* { dg-do run } */
/* { dg-options "-O3 -ftree-bitset-store-coalescing -fdump-tree-bitset_coalesce-details" } */

/* When the bit already has its desired value, the presence pointer need
   not be valid.  The word-store fast path would read it unconditionally.  */
__attribute__ ((noipa)) void
update (unsigned *values, const unsigned *presence, const int *literals,
	int limit, int rows, int rotation, int stride)
{
  for (int k = 0; k < limit; ++k)
    {
      int local_bit = (rotation + k + 1) % limit + 1;
      for (int i = 0; i < rows; ++i)
	{
	  int literal = literals[i];
	  __SIZE_TYPE__ offset = stride * (literal >> 1);
	  unsigned *row = values + offset * 2;
	  unsigned shift = local_bit & 31;
	  unsigned bit = 1U << shift;
	  int old_value = (row[local_bit >> 5] >> shift) & 1U;
	  int desired = ((i == k) ^ literal) & 1;
	  if (desired != old_value)
	    {
	      const unsigned *mask = presence + offset * 2;
	      if ((mask[local_bit >> 5] & bit) == 0)
		row[local_bit >> 5] ^= bit;
	    }
	}
    }
}

int
main (void)
{
  unsigned values[2] = { 2, 0 };
  int literal = 0;
  update (values, 0, &literal, 1, 1, 0, 1);
  if (values[0] != 2)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-not "created guarded packed-bit word-store fast path" "bitset_coalesce" } } */
