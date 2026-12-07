/* Verify that we cope with don't ICE on an empty dynamic exception
   specification that could be violated (PR analyzer/126903).  */

// { dg-require-effective-target c++14_down }
// { dg-prune-output "dynamic exception specifications are deprecated" }

int
foo();

void
bar() throw() { foo(); } // { dg-warning "throwing unexpected exception from 'bar'" }
// { dg-message "if 'int foo\\\(\\\)' throws an exception" "" { target *-*-* } .-1 }
