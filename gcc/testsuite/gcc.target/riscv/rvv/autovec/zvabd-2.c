/* { dg-do compile } */
/* { dg-additional-options "-march=rv64gcv_zvabd -mabi=lp64d -fno-vect-cost-model" } */

/* Zvabd only defines vabd[u] for SEW 8 and 16, and vwabda[u] for
   SEW 8 and 16 sources.  Make sure the unsupported 32/64-bit cases do
   not emit the new instructions.  */

#include <stdint-gcc.h>

static int64_t
abs64 (int64_t i)
{
  return i < 0 ? -i : i;
}

#define TEST_VABD(TYPE1, TYPE2)                                              \
  __attribute__((noipa)) void vabd_##TYPE1##_##TYPE2 (TYPE1 *__restrict dst, \
						      TYPE2 *__restrict a,   \
						      TYPE2 *__restrict b,   \
						      int n)                 \
  {                                                                          \
    int i;                                                                   \
    for (i = 0; i < n; i++)                                                  \
      dst[i] = abs64 ((int64_t) a[i] - (int64_t) b[i]);                      \
  }

#define TEST_VWABDA(TYPE1, TYPE2)                                         \
  __attribute__((noipa)) void                                             \
  vwabda_##TYPE1##_##TYPE2 (TYPE1 *__restrict dst, TYPE2 *__restrict a,   \
			    TYPE2 *__restrict b, int n)                   \
  {                                                                       \
    int i;                                                                \
    for (i = 0; i < n; i++)                                               \
      dst[i] += abs64 ((int64_t) a[i] - (int64_t) b[i]);                  \
  }

#define TEST_ALL()                    \
  TEST_VABD (int32_t, int32_t)        \
  TEST_VABD (uint32_t, uint32_t)      \
  TEST_VWABDA (int64_t, int32_t)      \
  TEST_VWABDA (uint64_t, uint32_t)

TEST_ALL()

/* Match the instruction mnemonics exactly; a bare \tvwabda would also match
   the .globl/.type/.size lines of the vwabda_* functions.  */
/* { dg-final { scan-assembler-not {\tvabdu?\.vv} } } */
/* { dg-final { scan-assembler-not {\tvwabdau?\.vv} } } */
