// P3568R4 - break label; and continue label;
// { dg-do compile { target c++29 } }

void
foo ()
{
 a:;		// { dg-message "definition of the first label" }
  goto a;	// { dg-error "reference to an ambiguous label 'a'" }
 a:;		// { dg-message "definition of the second label" }
}
