/* { dg-do compile } */
/* { dg-additional-options "-march=rv64imac_zvabd -mabi=lp64 -misa-spec=20191213 -fno-vect-cost-model" } */

/* Check that the Zvabd patterns are available when zvabd only implies
   zve32x rather than the full v extension.  In particular, do not enable
   the floating-point or double-precision extensions.  */

#include <stdint-gcc.h>

static int64_t
abs64 (int64_t i)
{
  return i < 0 ? -i : i;
}

#define TEST_VABS(TYPE1, TYPE2)                                              \
  __attribute__((noipa)) void vabs_##TYPE1##_##TYPE2 (TYPE1 *__restrict dst, \
						      TYPE2 *__restrict a,   \
						      int n)                 \
  {                                                                          \
    int i;                                                                   \
    for (i = 0; i < n; i++)                                                  \
      dst[i] = abs64 (a[i]);                                                 \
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

#define TEST_ALL()                 \
  TEST_VABS (int8_t, int8_t)       \
  TEST_VABS (int16_t, int16_t)     \
  TEST_VABD (int8_t, int8_t)       \
  TEST_VABD (uint8_t, uint8_t)     \
  TEST_VABD (int16_t, int16_t)     \
  TEST_VABD (uint16_t, uint16_t)   \
  TEST_VWABDA (int16_t, int8_t)    \
  TEST_VWABDA (uint16_t, uint8_t)  \
  TEST_VWABDA (int32_t, int16_t)   \
  TEST_VWABDA (uint32_t, uint16_t)

TEST_ALL()

/* { dg-final { scan-assembler-times {\tvabs\.v} 2 } } */
/* { dg-final { scan-assembler-times {\tvabd\.vv} 2 } } */
/* { dg-final { scan-assembler-times {\tvabdu\.vv} 2 } } */
/* { dg-final { scan-assembler-times {\tvwabda\.vv} 2 } } */
/* { dg-final { scan-assembler-times {\tvwabdau\.vv} 2 } } */
