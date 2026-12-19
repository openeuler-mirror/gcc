/* { dg-do compile } */
/* { dg-additional-options "-fgimple" } */

struct item { int value; };

__attribute__ ((externally_visible)) int __GIMPLE (ssa)
select_field (int n, struct item *p, struct item *q)
{
  struct item *res;
  int val;

  __BB (2):
  res_4 = n_1(D) != 0 ? p_2(D) : q_3(D);
  val_5 = res_4->value;
  return val_5;
}
