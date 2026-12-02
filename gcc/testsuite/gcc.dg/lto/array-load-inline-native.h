static unsigned tbl[16];

static unsigned __attribute__((noinline))
read_table (unsigned i)
{
  for (unsigned n = 0; n < 16; ++n)
    tbl[n] = n * 11 + 7;
  return tbl[i];
}

int main (int argc, char **argv)
{
  (void) argv;
  unsigned i = (unsigned) argc & 15;
  if (read_table (i) != i * 11 + 7)
    __builtin_abort ();
  return 0;
}
