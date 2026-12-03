// C++26 P1306R5 - Expansion statements
// { dg-do compile { target c++14 } }
// { dg-options "" }

void
foo (int x)
{
  switch (x)
    {
    case 1:
      template for (auto g : { 1, 2U, 3LL, 4ULL })	// { dg-warning "'template for' only available with" "" { target c++23_down } }
	{						// { dg-message " enters 'template for' statement" "" { target *-*-* } .-1 }
	case 2:						// { dg-error "jump to case label" }
	  break;
	}
    case 3:
      template for (auto g : { 1, 2U, 3LL, 4ULL })	// { dg-warning "'template for' only available with" "" { target c++23_down } }
	{						// { dg-message " enters 'template for' statement" "" { target *-*-* } .-1 }
	default:					// { dg-error "jump to case label" }
	  break;
	}
    }
  template for (auto g : { 1, 2U, 3LL, 4ULL })		// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      lab1:;						// { dg-error "identifier label 'lab1' in 'template for' body" "" { target c++26_down } }
    }
  switch (x)
    {
    case 1:
      template for (auto g : {})			// { dg-warning "'template for' only available with" "" { target c++23_down } }
	{						// { dg-message " enters 'template for' statement" "" { target *-*-* } .-1 }
	case 2:						// { dg-error "jump to case label" }
	  break;
	}
    case 3:
      template for (auto g : {})			// { dg-warning "'template for' only available with" "" { target c++23_down } }
	{						// { dg-message " enters 'template for' statement" "" { target *-*-* } .-1 }
	default:					// { dg-error "jump to case label" }
	  break;
	}
    }
  template for (auto g : {})				// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      lab2:;						// { dg-error "identifier label 'lab2' in 'template for' body" "" { target c++26_down } }
    }
  if (x == 17)						// { dg-error "reference to a label 'lab3' inside of 'template for' body" "" { target c++29 } .+1 }
    goto lab3;						// { dg-error "label 'lab3' used but not defined" "" { target c++26_down } }
  template for (auto g : { 1, 2U, 3LL, 4ULL })		// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      lab3:;						// { dg-error "identifier label 'lab3' in 'template for' body" "" { target c++26_down } }
    }							// { dg-message "definition of the label" "" { target c++29 } .-1 }
  template for (auto g : { 1, 2U, 3LL, 4ULL })		// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      lab4:;						// { dg-error "identifier label 'lab4' in 'template for' body" "" { target c++26_down } }
    }							// { dg-message "definition of the label" "" { target c++29 } .-1 }
  if (x == 18)						// { dg-error "reference to a label 'lab4' inside of 'template for' body" "" { target c++29 } .+1 }
    goto lab4;						// { dg-error "label 'lab4' used but not defined" "" { target c++26_down } }
  template for (auto g : { 1, 2U, 3LL, 4ULL })		// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      if (x == 19)					// { dg-error "reference to a label 'lab5' inside of 'template for' body" "" { target c++29 } .+1 }
	goto lab5;					// { dg-error "label 'lab5' used but not defined" "" { target c++26_down } }
      lab5:;						// { dg-error "identifier label 'lab5' in 'template for' body" "" { target c++26_down } }
    }							// { dg-message "definition of the label" "" { target c++29 } .-1 }
  template for (auto g : { 1, 2U, 3LL, 4ULL })		// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      lab6:;						// { dg-error "identifier label 'lab6' in 'template for' body" "" { target c++26_down } }
							// { dg-message "definition of the label" "" { target c++29 } .-1 }
      if (x == 20)					// { dg-error "reference to a label 'lab6' inside of 'template for' body" "" { target c++29 } .+1 }
	goto lab6;					// { dg-error "label 'lab6' used but not defined" "" { target c++26_down } }
    }
  if (x == 21)						// { dg-error "reference to a label 'lab7' inside of 'template for' body" "" { target c++29 } .+1 }
    goto lab7;						// { dg-error "label 'lab7' used but not defined" "" { target c++26_down } }
  template for (auto g : {})				// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      lab7:;						// { dg-error "identifier label 'lab7' in 'template for' body" "" { target c++26_down } }
    }							// { dg-message "definition of the label" "" { target c++29 } .-1 }
  template for (auto g : {})				// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      lab8:;						// { dg-error "identifier label 'lab8' in 'template for' body" "" { target c++26_down } }
    }							// { dg-message "definition of the label" "" { target c++29 } .-1 }
  if (x == 22)						// { dg-error "reference to a label 'lab8' inside of 'template for' body" "" { target c++29 } .+1 }
    goto lab8;						// { dg-error "label 'lab8' used but not defined" "" { target c++26_down } }
  template for (auto g : {})				// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      if (x == 23)					// { dg-error "reference to a label 'lab9' inside of 'template for' body" "" { target c++29 } .+1 }
	goto lab9;					// { dg-error "label 'lab9' used but not defined" "" { target c++26_down } }
      lab9:;						// { dg-error "identifier label 'lab9' in 'template for' body" "" { target c++26_down } }
    }							// { dg-message "definition of the label" "" { target c++29 } .-1 }
  template for (auto g : {})				// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      lab10:;						// { dg-error "identifier label 'lab10' in 'template for' body" "" { target c++26_down } }
							// { dg-message "definition of the label" "" { target c++29 } .-1 }
      if (x == 24)					// { dg-error "reference to a label 'lab10' inside of 'template for' body" "" { target c++29 } .+1 }
	goto lab10;					// { dg-error "label 'lab10' used but not defined" "" { target c++26_down } }
    }
}

template <typename T, T N>
void
bar (int x)
{
  switch (x)
    {
    case 1:
      template for (auto g : { 1, N, 3LL, 4ULL })	// { dg-warning "'template for' only available with" "" { target c++23_down } }
	{						// { dg-message " enters 'template for' statement" "" { target *-*-* } .-1 }
	case 2:						// { dg-error "jump to case label" }
	  break;
	}
    case 3:
      template for (auto g : { 1, N, 3LL, 4ULL })	// { dg-warning "'template for' only available with" "" { target c++23_down } }
	{						// { dg-message " enters 'template for' statement" "" { target *-*-* } .-1 }
	default:					// { dg-error "jump to case label" }
	  break;
	}
    }
  template for (auto g : { 1, 2U, N, 4ULL })		// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      lab1:;						// { dg-error "identifier label 'lab1' in 'template for' body" "" { target c++26_down } }
    }
  switch (x)
    {
    case 1:
      template for (auto g : {})			// { dg-warning "'template for' only available with" "" { target c++23_down } }
	{						// { dg-message " enters 'template for' statement" "" { target *-*-* } .-1 }
	case 2:						// { dg-error "jump to case label" }
	  break;
	}
    case 3:
      template for (auto g : {})			// { dg-warning "'template for' only available with" "" { target c++23_down } }
	{						// { dg-message " enters 'template for' statement" "" { target *-*-* } .-1 }
	default:					// { dg-error "jump to case label" }
	  break;
	}
    }
  template for (auto g : {})				// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      lab2:;						// { dg-error "identifier label 'lab2' in 'template for' body" "" { target c++26_down } }
    }
  if (x == 17)						// { dg-error "reference to a label 'lab3' inside of 'template for' body" "" { target c++29 } .+1 }
    goto lab3;						// { dg-error "label 'lab3' used but not defined" "" { target c++26_down } }
  template for (auto g : { 1, N, 3LL, 4ULL })		// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {							// { dg-error "jump to label 'lab3'" "" { target c++29 } .+1 }
      lab3:;						// { dg-error "identifier label 'lab3' in 'template for' body" "" { target c++26_down } }
    }							// { dg-message "definition of the label" "" { target c++29 } .-1 }
  template for (auto g : { 1, N, 3LL, 4ULL })		// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {							// { dg-error "jump to label 'lab4'" "" { target c++29 } .+1 }
      lab4:;						// { dg-error "identifier label 'lab4' in 'template for' body" "" { target c++26_down } }
    }							// { dg-message "definition of the label" "" { target c++29 } .-1 }
  if (x == 18)						// { dg-error "reference to a label 'lab4' inside of 'template for' body" "" { target c++29 } .+1 }
    goto lab4;						// { dg-error "label 'lab4' used but not defined" "" { target c++26_down } }
  template for (auto g : { 1, N, 3LL, 4ULL })		// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      if (x == 19)					// { dg-error "reference to a label 'lab5' inside of 'template for' body" "" { target c++29 } .+1 }
	goto lab5;					// { dg-error "label 'lab5' used but not defined" "" { target c++26_down } }
							// { dg-error "jump to label 'lab5'" "" { target c++29 } .+1 }
      lab5:;						// { dg-error "identifier label 'lab5' in 'template for' body" "" { target c++26_down } }
    }							// { dg-message "definition of the label" "" { target c++29 } .-1 }
  template for (auto g : { 1, N, 3LL, 4ULL })		// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {							// { dg-error "jump to label 'lab6'" "" { target c++29 } .+1 }
      lab6:;						// { dg-error "identifier label 'lab6' in 'template for' body" "" { target c++26_down } }
							// { dg-message "definition of the label" "" { target c++29 } .-1 }
      if (x == 20)					// { dg-error "reference to a label 'lab6' inside of 'template for' body" "" { target c++29 } .+1 }
	goto lab6;					// { dg-error "label 'lab6' used but not defined" "" { target c++26_down } }
    }							// { dg-error "label 'lab7' used but not defined" "" { target c++29 } .+2 }
  if (x == 21)						// { dg-error "reference to a label 'lab7' inside of 'template for' body" "" { target c++29 } .+1 }
    goto lab7;						// { dg-error "label 'lab7' used but not defined" "" { target c++26_down } }
  template for (auto g : {})				// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      lab7:;						// { dg-error "identifier label 'lab7' in 'template for' body" "" { target c++26_down } }
    }							// { dg-message "definition of the label" "" { target c++29 } .-1 }
  template for (auto g : {})				// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      lab8:;						// { dg-error "identifier label 'lab8' in 'template for' body" "" { target c++26_down } }
    }							// { dg-message "definition of the label" "" { target c++29 } .-1 }
							// { dg-error "label 'lab8' used but not defined" "" { target c++29 } .+2 }
  if (x == 22)						// { dg-error "reference to a label 'lab8' inside of 'template for' body" "" { target c++29 } .+1 }
    goto lab8;						// { dg-error "label 'lab8' used but not defined" "" { target c++26_down } }
  template for (auto g : {})				// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      if (x == 23)					// { dg-error "reference to a label 'lab9' inside of 'template for' body" "" { target c++29 } .+1 }
	goto lab9;
      lab9:;						// { dg-error "identifier label 'lab9' in 'template for' body" "" { target c++26_down } }
    }							// { dg-message "definition of the label" "" { target c++29 } .-1 }
  template for (auto g : {})				// { dg-warning "'template for' only available with" "" { target c++23_down } }
    {
      lab10:;						// { dg-error "identifier label 'lab10' in 'template for' body" "" { target c++26_down } }
							// { dg-message "definition of the label" "" { target c++29 } .-1 }
      if (x == 24)					// { dg-error "reference to a label 'lab10' inside of 'template for' body" "" { target c++29 } .+1 }
	goto lab10;
    }
}

void
baz (int x)
{
  bar <unsigned, 2U> (x);
}
