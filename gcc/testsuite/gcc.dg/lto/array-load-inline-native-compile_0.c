/* { dg-lto-do run } */
/* { dg-lto-options { { -O3 -flto -flto-partition=one -fno-ipa-cp -fno-ipa-cp-clone -fdump-tree-optimized -fipa-array-load-inline } } } */
/* { dg-suppress-ld-options "-fipa-array-load-inline" } */

#include "array-load-inline-native.h"

/* { dg-final { scan-ltrans-tree-dump "= tbl\\[" "optimized" } } */
