/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvl4096b_zvabd -mabi=lp64d -O3 -mrvv-max-lmul=m8" } */

/* Check that the Zvabd patterns are also available for fixed-length
   (VLS) vector modes.  */

#include <stdint-gcc.h>

static int64_t
abs64 (int64_t i)
{
  return i < 0 ? -i : i;
}

#define TEST_VABS(TYPE, NUM)                                              \
  __attribute__((noipa)) void vabs_##TYPE##_##NUM (TYPE *__restrict dst, \
						   TYPE *__restrict a)   \
  {                                                                      \
    int i;                                                               \
    for (i = 0; i < NUM; i++)                                            \
      dst[i] = abs64 (a[i]);                                             \
  }

#define TEST_VABD(TYPE, NUM)                                              \
  __attribute__((noipa)) void vabd_##TYPE##_##NUM (TYPE *__restrict dst, \
						   TYPE *__restrict a,   \
						   TYPE *__restrict b)   \
  {                                                                      \
    int i;                                                               \
    for (i = 0; i < NUM; i++)                                            \
      dst[i] = abs64 ((int64_t) a[i] - (int64_t) b[i]);                  \
  }

#define TEST_VWABDA(TYPE1, TYPE2, NUM)                                    \
  __attribute__((noipa)) void                                             \
  vwabda_##TYPE1##_##TYPE2##_##NUM (TYPE1 *__restrict dst,                \
				    TYPE2 *__restrict a,                  \
				    TYPE2 *__restrict b)                  \
  {                                                                       \
    int i;                                                                \
    for (i = 0; i < NUM; i++)                                             \
      dst[i] += abs64 ((int64_t) a[i] - (int64_t) b[i]);                  \
  }

#define TEST_ALL()                    \
  TEST_VABS (int8_t, 4)               \
  TEST_VABS (int8_t, 8)               \
  TEST_VABS (int16_t, 4)              \
  TEST_VABS (int16_t, 8)              \
  TEST_VABD (int8_t, 4)               \
  TEST_VABD (int8_t, 8)               \
  TEST_VABD (int8_t, 16)              \
  TEST_VABD (uint8_t, 4)              \
  TEST_VABD (uint8_t, 8)              \
  TEST_VABD (uint8_t, 16)             \
  TEST_VABD (int16_t, 4)              \
  TEST_VABD (int16_t, 8)              \
  TEST_VABD (uint16_t, 4)             \
  TEST_VABD (uint16_t, 8)             \
  TEST_VWABDA (int16_t, int8_t, 4)    \
  TEST_VWABDA (int16_t, int8_t, 8)    \
  TEST_VWABDA (int16_t, int8_t, 16)   \
  TEST_VWABDA (uint16_t, uint8_t, 4)  \
  TEST_VWABDA (uint16_t, uint8_t, 8)  \
  TEST_VWABDA (uint16_t, uint8_t, 16)

TEST_ALL()

/* { dg-final { scan-assembler {\tvabs\.v} } } */
/* { dg-final { scan-assembler {\tvabd\.vv} } } */
/* { dg-final { scan-assembler {\tvabdu\.vv} } } */
/* { dg-final { scan-assembler {\tvwabda\.vv} } } */
/* { dg-final { scan-assembler {\tvwabdau\.vv} } } */
/* { dg-final { scan-assembler-not {csrr} } } */
