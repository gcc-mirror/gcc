/* { dg-do compile } */

/* This used to ICE for non-string attribute arguments.  */

void __attribute__ ((indirect_branch (1))) f1 (void); /* { dg-warning "attribute requires a string constant argument" } */
void __attribute__ ((indirect_branch_jump (1))) f2 (void); /* { dg-warning "attribute requires a string constant argument" } */
void __attribute__ ((indirect_branch_call (1))) f3 (void); /* { dg-warning "attribute requires a string constant argument" } */
void __attribute__ ((function_return (1))) f4 (void); /* { dg-warning "attribute requires a string constant argument" } */
void __attribute__ ((function_return_reg (1))) f5 (void); /* { dg-warning "attribute requires a string constant argument" } */
void __attribute__ ((function_return_mem (1))) f6 (void); /* { dg-warning "attribute requires a string constant argument" } */
