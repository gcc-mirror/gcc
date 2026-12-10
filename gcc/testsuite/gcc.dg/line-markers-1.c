/* { dg-do compile } */
/* { dg-additional-options "-fpreprocessed -fdiagnostics-show-caret" } */
# 1 "orig.c"
# 1 "orig.c"
int test (void)
{
# 7 "orig.c"
  return this_variable_does_not_exist;
}

/* Verify that we print the source code for the diagnostic with -fpreprocessed
   (PR preprocessor/79106).  */
/* { dg-begin-multiline-output "" }
orig.c: In function 'test':
orig.c:7:10: error: 'this_variable_does_not_exist' undeclared (first use in this function)
   return this_variable_does_not_exist;
          ^~~~~~~~~~~~~~~~~~~~~~~~~~~~
orig.c:7:10: note: each undeclared identifier is reported only once for each function it appears in
   { dg-end-multiline-output "" } */
