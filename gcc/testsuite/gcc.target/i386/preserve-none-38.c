/* { dg-do compile } */

__attribute__ ((no_caller_saved_registers, preserve_none)) void f1 (void); /* { dg-error "'preserve_none' and 'no_caller_saved_registers' attributes are not compatible" } */
__attribute__ ((no_callee_saved_registers, preserve_none)) void f2 (void); /* { dg-error "'preserve_none' and 'no_callee_saved_registers' attributes are not compatible" } */
