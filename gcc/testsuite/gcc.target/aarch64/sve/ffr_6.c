/* { dg-options "-mcpu=neoverse-v2 -Ofast --param=vect-hssr-usage=3 -mmax-vectorization" } */

#include <stdbool.h>

/* Check that we can permute the loop masks if required if we cannot
   create them traditionally because of overflow risk.

   Check this doesn't ICE.  */

int isdigit(int);
char e;
bool c(void) {
  for (char *d; d < &e; d++)
    if (isdigit(*d))
      return false;
  return true;
}
