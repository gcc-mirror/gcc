// P3568R4 - break label; and continue label;
// { dg-do compile }
// { dg-options "" }

void
foo (int x)
{
 lab1:;				// { dg-message "refers to label 'lab1' labeling some other statement" }
  if (x == 42)
    goto lab2;			// { dg-message "label 'lab2' referenced earlier from here" }
 lab3:
  for (int i = 0; i < 42; ++i)
   mylabel4:
    for (int j = 0; j < 42; ++j)
      if (x == 43)
	break lab4;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
				// { dg-error "'break' statement operand 'lab4' does not refer to a containing named loop or 'switch'; did you mean 'lab3'\\\?" "" { target *-*-* } .-1 }
      else if (x == 44)
	continue mylabel5;	// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
				// { dg-error "'continue' statement operand 'mylabel5' does not refer to a containing named loop; did you mean 'mylabel4'\\\?" "" { target *-*-* } .-1 }
 lab6:
  for (int i = 0; i < 42; ++i)
   mylabel6:
    for (int j = 0; j < 42; ++j)
      if (x == 45)
	break lab1;		// { dg-warning "'break' statement with an identifier only available with" "" { target c++26_down } }
				// { dg-error "'break' statement operand 'lab1' does not refer to a containing named loop or 'switch'" "" { target *-*-* } .-1 }
      else if (x == 46)
	continue lab2;		// { dg-warning "'continue' statement with an identifier only available with" "" { target c++26_down } }
				// { dg-error "'continue' statement operand 'lab2' does not refer to a containing named loop" "" { target *-*-* } .-1 }
 lab2:;
 lab4:;
}
