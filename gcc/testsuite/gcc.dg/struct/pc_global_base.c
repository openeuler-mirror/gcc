/* { dg-do run } */
/* { dg-require-effective-target lto } */
/* { dg-additional-options "-flto -fdata-sections" } */

struct node
{
  struct node *next;
  int value;
};

static struct node *nodes;

int
main (void)
{
  nodes = __builtin_calloc (100, sizeof (*nodes));
  for (unsigned int i = 0; i < 100; ++i)
    {
      nodes[i].next = &nodes[i];
      nodes[i].value = i;
    }
  for (unsigned int i = 0; i < 100; ++i)
    if (nodes[i].next->value != (int) i)
      __builtin_abort ();
  return 0;
}
