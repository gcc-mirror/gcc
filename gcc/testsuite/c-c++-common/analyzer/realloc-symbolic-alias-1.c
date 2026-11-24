/* Verify that a buffer moved by realloc isn't treated as possibly
   aliasing a struct reached via the initial contents of an array at a
   symbolic index (as in flex's YY_CURRENT_BUFFER_LVALUE).  */

#include "analyzer-decls.h"

typedef __SIZE_TYPE__ size_t;

struct buf
{
  char *ch;
  int size;
};

struct buf **stack;
size_t top;

void
test_realloc (void)
{
  struct buf *b = stack[top];
  b->size = 42;
  b->ch = (char *) __builtin_realloc (b->ch, 100);
  if (!b->ch)
    __builtin_abort ();
  __analyzer_eval (b->size == 42); /* { dg-warning "TRUE" } */
}
