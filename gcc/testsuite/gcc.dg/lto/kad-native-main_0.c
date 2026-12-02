/* Ordinary LTO must not inspect inline clones as protected entry points.  */
/* { dg-lto-do run } */
/* { dg-lto-options { { -O3 -flto -fno-early-inlining } } } */
int main (int argc, char **argv)
{
  return argc == 0;
}

__attribute__((used, externally_visible)) int invoke_main (void)
{
  return main (0, 0);
}
