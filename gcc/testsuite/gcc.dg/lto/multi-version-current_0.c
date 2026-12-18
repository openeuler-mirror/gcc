/* This compiler's slim objects must be claimed by its own LTO plugin.  */
/* { dg-lto-do run } */
/* { dg-require-linker-plugin "" } */
/* { dg-lto-options { { -O2 -flto -fno-fat-lto-objects } } } */
/* { dg-extra-ld-options "-fuse-linker-plugin -Wl,-plugin-opt=-multi-version-lto-parse" } */

extern int current_version (void);

int
main (void)
{
  return current_version () != 42;
}
