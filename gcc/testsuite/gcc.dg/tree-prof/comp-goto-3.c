/* { dg-require-effective-target label_values } */
/* { dg-require-effective-target indirect_jumps } */
/* { dg-options "-O2 -fprofile-partial-training -fdump-ipa-profile -fdump-tree-optimized-blocks-details" } */

/* With -fprofile-partial-training the recovered counts of the computed goto
   edges must stay measured rather than become guesses.  */

#include "comp-goto-2.c"

/* { dg-final-use-not-autofdo { scan-ipa-dump-times "Computed goto edge from \[0-9\]+ to \[0-9\]+, count: \[1-9\]" 4 "profile" } } */
/* { dg-final-use-not-autofdo { scan-tree-dump-not "\\(guessed\\)\\\]\[^\\n\\r\]*\\(ABNORMAL" "optimized" } } */
