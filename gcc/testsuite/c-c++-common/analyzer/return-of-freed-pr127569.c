#include <stdlib.h>
#include <string.h>

char *
f(const char *s)
{
  char  *dup;

  dup = strdup(s); /* { dg-message "allocated here" } */
  if (dup == NULL)
    return NULL;

  if (strlen(dup) == 42)
    free(dup); /* { dg-message "freed here" } */

  return dup; /* { dg-warning "return of freed pointer" } */
  /* { dg-message "return of freed pointer '<unknown>'; freed at" "" { target *-*-* } .-1 } */
}
