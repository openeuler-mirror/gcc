/* { dg-lto-do run } */
/* { dg-lto-options { { -O3 -flto -flto-partition=one -fno-ipa-cp -fno-ipa-cp-clone -fdump-tree-optimized } } } */
/* { dg-extra-ld-options "-fipa-array-load-inline" } */

#include "array-load-inline-native.h"

/* { dg-final { scan-ltrans-tree-dump-not "= tbl\\[" "optimized" } } */
