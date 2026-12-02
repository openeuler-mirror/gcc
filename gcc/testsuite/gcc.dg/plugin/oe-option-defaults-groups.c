/* { dg-do compile } */
/* { dg-options "-O2 -fno-inline-memcmp -ftree-constant-byte-range -fno-tree-immutable-loop-specialization -fipa-value-specialization -fno-ipa-value-specialization-cold -falign-loops=8" } */

int value;
