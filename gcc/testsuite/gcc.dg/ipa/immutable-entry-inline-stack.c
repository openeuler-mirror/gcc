/* A single-use immutable specialization must honor stack growth limits.  */
/* { dg-do compile } */
/* { dg-options "-O3 -fipa-value-specialization -fno-ipa-value-specialization-loop -fno-ipa-value-specialization-shared-loop -fno-optimize-sibling-calls --param=early-inlining-insns=0 --param=max-inline-insns-auto=8 --param=max-inline-insns-single=8 --param=ipa-cp-eval-threshold=0 --param=large-stack-frame-growth=0 -fdump-ipa-cp-details -fdump-ipa-inline-details" } */

static const unsigned char program[] = { 4, 5, 6, 7 };

static unsigned
interpret (const unsigned char *p, unsigned x)
{
  unsigned char scratch[4096];
  __asm__ volatile ("" : : "r" (scratch) : "memory");
  if (!p)
    return x;
  if (p[0] == 4)
    x += p[1];
  if (p[2] & 4)
    x ^= p[3];
  for (unsigned i = 0; i < p[2]; ++i)
    x += i ^ p[3];
  return x;
}

unsigned
selected (unsigned x, int use_program)
{
  unsigned char scratch[256];
  __asm__ volatile ("" : : "r" (scratch) : "memory");
  if (use_program)
    return interpret (program, x) ^ 19;
  return x;
}

unsigned
dynamic (const unsigned char *p, unsigned x)
{
  return interpret (p, x) - 4;
}

/* { dg-final { scan-ipa-dump "Creating a specialized node of interpret" "cp" } } */
/* { dg-final { scan-ipa-dump "selected/.* -> interpret\\.constprop/.*large-stack-frame-growth limit reached" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined interpret\\.constprop/.* into selected/" "inline" } } */
