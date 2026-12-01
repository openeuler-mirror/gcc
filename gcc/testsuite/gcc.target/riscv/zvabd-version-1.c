/* { dg-do compile } */
/* { dg-options "-march=rv64imac_zvabd0p9 -mabi=lp64" } */

/* Zvabd 0.9 changed the instruction encodings and is not compatible with
   0.7, the only version implemented by GCC.  The explicit version must be
   rejected instead of silently generating 0.7 instructions for an ISA
   string (and ELF attribute) that claims 0.9.  */

int
foo (void)
{
  return 0;
}

/* { dg-error "unsupported version 0p9 for extension 'zvabd'" "" { target *-*-* } 0 } */
