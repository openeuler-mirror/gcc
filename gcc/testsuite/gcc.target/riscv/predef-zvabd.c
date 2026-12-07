/* { dg-do compile } */
/* Explicitly requesting the implemented 0.7 version must be accepted.  */
/* { dg-options "-O2 -march=rv64imac_zvabd0p7 -mabi=lp64 -misa-spec=20191213" } */
/* The .attribute arch directive below becomes the ELF Tag_RISCV_arch
   attribute for objects built with these options.  Instruction encoding
   is selected by the assembler; zvabd-run-1.c executes the instructions
   so a mismatched assembler is caught at run time.  */
/* { dg-final { scan-assembler {\.attribute[[:space:]]+arch,[[:space:]]+"rv64[^"]*_zvabd0p7"} } } */

/* Unlike upstream, Zvabd implies zve32x rather than the full v extension.
   Check that no floating-point or full-vector extension is enabled.  */

int
main ()
{
#ifndef __riscv_arch_test
#error "__riscv_arch_test"
#endif

#if __riscv_xlen != 64
#error "__riscv_xlen"
#endif

#if !defined(__riscv_i)
#error "__riscv_i"
#endif

#if !defined(__riscv_m)
#error "__riscv_m"
#endif

#if !defined(__riscv_a)
#error "__riscv_a"
#endif

#if !defined(__riscv_c)
#error "__riscv_c"
#endif

#if !defined(__riscv_zvabd)
#error "__riscv_zvabd"
#endif

#if __riscv_zvabd != 7000
#error "__riscv_zvabd != 7000"
#endif

#if !defined(__riscv_vector)
#error "__riscv_vector"
#endif

#if __riscv_vector != 1
#error "__riscv_vector != 1"
#endif

#if !defined(__riscv_zve32x)
#error "__riscv_zve32x"
#endif

#if __riscv_zve32x != 1000000
#error "__riscv_zve32x != 1000000"
#endif

#if !defined(__riscv_zvl32b)
#error "__riscv_zvl32b"
#endif

#if __riscv_zvl32b != 1000000
#error "__riscv_zvl32b != 1000000"
#endif

#if defined(__riscv_v)
#error "__riscv_v"
#endif

#if defined(__riscv_f)
#error "__riscv_f"
#endif

#if defined(__riscv_d)
#error "__riscv_d"
#endif

#if defined(__riscv_flen)
#error "__riscv_flen"
#endif

#if defined(__riscv_zve32f)
#error "__riscv_zve32f"
#endif

#if defined(__riscv_zve64x)
#error "__riscv_zve64x"
#endif

  return 0;
}
