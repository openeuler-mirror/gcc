/* { dg-do run { target { rv64 && riscv_zvabd_ok } } } */
/* { dg-additional-options "-march=rv64imac_zvabd -mabi=lp64 -misa-spec=20191213 -O3 -ftree-vectorize -fno-vect-cost-model" } */

#include <stdint-gcc.h>

#define N 128

static int8_t va8[N], vb8[N], vd8[N], vr8[N];
static uint8_t ua8[N], ub8[N], ud8[N], ur8[N];
static int16_t va16[N], vb16[N], vd16[N], vr16[N];
static uint16_t ua16[N], ub16[N], ud16[N], ur16[N];
static int32_t vd32[N], vr32[N];
static uint32_t ud32[N], ur32[N];

static int64_t
abs64 (int64_t i)
{
  return i < 0 ? -i : i;
}

#define DEF_VABS(NAME, TYPE)                                              \
  __attribute__((noipa)) static void NAME (TYPE *__restrict dst,          \
					   TYPE *__restrict a)            \
  {                                                                       \
    int i;                                                                \
    for (i = 0; i < N; i++)                                               \
      dst[i] = abs64 (a[i]);                                              \
  }

#define DEF_VABD(NAME, TYPE)                                              \
  __attribute__((noipa)) static void NAME (TYPE *__restrict dst,          \
					   TYPE *__restrict a,            \
					   TYPE *__restrict b)            \
  {                                                                       \
    int i;                                                                \
    for (i = 0; i < N; i++)                                               \
      dst[i] = abs64 ((int64_t) a[i] - (int64_t) b[i]);                   \
  }

#define DEF_VWABDA(NAME, TYPE1, TYPE2)                                    \
  __attribute__((noipa)) static void NAME (TYPE1 *__restrict dst,         \
					   TYPE2 *__restrict a,           \
					   TYPE2 *__restrict b)           \
  {                                                                       \
    int i;                                                                \
    for (i = 0; i < N; i++)                                               \
      dst[i] += abs64 ((int64_t) a[i] - (int64_t) b[i]);                  \
  }

#define DEF_REF_VABS(NAME, TYPE)                                    \
  __attribute__((noipa, optimize ("no-tree-vectorize"))) static void \
  NAME (TYPE *__restrict dst, TYPE *__restrict a)                   \
  {                                                                 \
    int i;                                                          \
    for (i = 0; i < N; i++)                                         \
      dst[i] = abs64 (a[i]);                                        \
  }

#define DEF_REF_VABD(NAME, TYPE)                                    \
  __attribute__((noipa, optimize ("no-tree-vectorize"))) static void \
  NAME (TYPE *__restrict dst, TYPE *__restrict a, TYPE *__restrict b) \
  {                                                                 \
    int i;                                                          \
    for (i = 0; i < N; i++)                                         \
      dst[i] = abs64 ((int64_t) a[i] - (int64_t) b[i]);             \
  }

#define DEF_REF_VWABDA(NAME, TYPE1, TYPE2)                          \
  __attribute__((noipa, optimize ("no-tree-vectorize"))) static void \
  NAME (TYPE1 *__restrict dst, TYPE2 *__restrict a, TYPE2 *__restrict b) \
  {                                                                 \
    int i;                                                          \
    for (i = 0; i < N; i++)                                         \
      dst[i] += abs64 ((int64_t) a[i] - (int64_t) b[i]);            \
  }

DEF_VABS (test_vabs_i8, int8_t)
DEF_VABD (test_vabd_i8, int8_t)
DEF_VABD (test_vabd_u8, uint8_t)
DEF_VABD (test_vabd_i16, int16_t)
DEF_VABD (test_vabd_u16, uint16_t)
DEF_VWABDA (test_vwabda_i8_i16, int16_t, int8_t)
DEF_VWABDA (test_vwabda_u8_u16, uint16_t, uint8_t)
DEF_VWABDA (test_vwabda_i16_i32, int32_t, int16_t)
DEF_VWABDA (test_vwabda_u16_u32, uint32_t, uint16_t)

DEF_REF_VABS (ref_vabs_i8, int8_t)
DEF_REF_VABD (ref_vabd_i8, int8_t)
DEF_REF_VABD (ref_vabd_u8, uint8_t)
DEF_REF_VABD (ref_vabd_i16, int16_t)
DEF_REF_VABD (ref_vabd_u16, uint16_t)
DEF_REF_VWABDA (ref_vwabda_i8_i16, int16_t, int8_t)
DEF_REF_VWABDA (ref_vwabda_u8_u16, uint16_t, uint8_t)
DEF_REF_VWABDA (ref_vwabda_i16_i32, int32_t, int16_t)
DEF_REF_VWABDA (ref_vwabda_u16_u32, uint32_t, uint16_t)

static void
check (const void *got, const void *want, int size, int n)
{
  const unsigned char *g = got;
  const unsigned char *w = want;
  int i;

  for (i = 0; i < n * size; i++)
    if (g[i] != w[i])
      __builtin_abort ();
}

int
main ()
{
  int i;

  for (i = 0; i < N; i++)
    {
      /* Include both sign combinations of the extreme 8-bit values.  */
      va8[i] = (i & 1) ? INT8_MIN : INT8_MAX;
      vb8[i] = (i & 2) ? INT8_MIN : INT8_MAX;
      ua8[i] = (i & 1) ? 0 : UINT8_MAX;
      ub8[i] = (i & 2) ? 0 : UINT8_MAX;

      va16[i] = (i & 1) ? INT16_MIN : INT16_MAX;
      vb16[i] = (i & 2) ? INT16_MIN : INT16_MAX;
      ua16[i] = (i & 1) ? 0 : UINT16_MAX;
      ub16[i] = (i & 2) ? 0 : UINT16_MAX;

      /* Use a nonzero accumulator for the widening operations.  */
      vd16[i] = (int16_t) (i * 3 - 100);
      ud16[i] = (uint16_t) (i * 5 + 1);
      vd32[i] = i * 7 - 300;
      ud32[i] = i * 11 + 3;
    }

  ref_vabs_i8 (vr8, va8);
  test_vabs_i8 (vd8, va8);
  check (vd8, vr8, sizeof (vd8[0]), N);

  ref_vabd_i8 (vr8, va8, vb8);
  test_vabd_i8 (vd8, va8, vb8);
  check (vd8, vr8, sizeof (vd8[0]), N);

  ref_vabd_u8 (ur8, ua8, ub8);
  test_vabd_u8 (ud8, ua8, ub8);
  check (ud8, ur8, sizeof (ud8[0]), N);

  ref_vabd_i16 (vr16, va16, vb16);
  test_vabd_i16 (vd16, va16, vb16);
  check (vd16, vr16, sizeof (vd16[0]), N);

  ref_vabd_u16 (ur16, ua16, ub16);
  test_vabd_u16 (ud16, ua16, ub16);
  check (ud16, ur16, sizeof (ud16[0]), N);

  /* Reinitialize the accumulators before each widening test.  */
  for (i = 0; i < N; i++)
    {
      vd16[i] = vr16[i] = (int16_t) (i * 3 - 100);
      ud16[i] = ur16[i] = (uint16_t) (i * 5 + 1);
      vd32[i] = vr32[i] = i * 7 - 300;
      ud32[i] = ur32[i] = i * 11 + 3;
    }

  ref_vwabda_i8_i16 (vr16, va8, vb8);
  test_vwabda_i8_i16 (vd16, va8, vb8);
  check (vd16, vr16, sizeof (vd16[0]), N);

  ref_vwabda_u8_u16 (ur16, ua8, ub8);
  test_vwabda_u8_u16 (ud16, ua8, ub8);
  check (ud16, ur16, sizeof (ud16[0]), N);

  ref_vwabda_i16_i32 (vr32, va16, vb16);
  test_vwabda_i16_i32 (vd32, va16, vb16);
  check (vd32, vr32, sizeof (vd32[0]), N);

  ref_vwabda_u16_u32 (ur32, ua16, ub16);
  test_vwabda_u16_u32 (ud32, ua16, ub16);
  check (ud32, ur32, sizeof (ud32[0]), N);

  return 0;
}
