// P3568R4 - break label; and continue label;
// { dg-do compile { target c++29 } }

bool
foo (int x)
{
 l1:;
  for (int i = 0; i < 2; ++i)
    {
      if (x == 1)
	break l1;		// { dg-error "'break' statement operand 'l1' does not refer to a containing named loop or 'switch'" }
      if (x == 2)
	continue l1;		// { dg-error "'continue' statement operand 'l1' does not refer to a containing named loop" }
     l2:;
      if (x == 3)
	break l2;		// { dg-error "'break' statement operand 'l2' does not refer to a containing named loop or 'switch'" }
      if (x == 4)
	continue l2;		// { dg-error "'continue' statement operand 'l2' does not refer to a containing named loop" }
     l3:
      {
	if (x == 5)
	  break l3;		// { dg-error "'break' statement operand 'l3' does not refer to a containing named loop or 'switch'" }
	if (x == 6)
	  continue l3;		// { dg-error "'continue' statement operand 'l3' does not refer to a containing named loop" }
      }
      if (x == 7)
       l4:
	break l4;		// { dg-error "'break' statement operand 'l4' does not refer to a containing named loop or 'switch'" }
      if (x == 8)
       l5:
	continue l5;		// { dg-error "'continue' statement operand 'l5' does not refer to a containing named loop" }
     l6:
      if (x == 9)
	break l6;		// { dg-error "'break' statement operand 'l6' does not refer to a containing named loop or 'switch'" }
     l7:
      if (x == 10)
	continue l7;		// { dg-error "'continue' statement operand 'l7' does not refer to a containing named loop" }
    }
 l2: l3: l4: l5: l6: l7: l7: l8:
  for (int i = 0; i < 2; ++i)
    {
      if (x == 1)
	break l7;
      if (x == 2)
	continue l7;
     l2:;
      if (x == 3)
	break l2;
      if (x == 4)
	continue l2;
     l3:			// { dg-message "refers to label 'l3' labeling some other statement" }
      {
	if (x == 5)
	  break l3;		// { dg-error "'break' statement operand 'l3' does not refer to a containing named loop or 'switch'" }
	if (x == 6)
	  continue l3;		// { dg-error "'continue' statement operand 'l3' does not refer to a containing named loop" }
      }
      if (x == 7)
       l4:			// { dg-message "refers to label 'l4' labeling some other statement" }
	break l4;		// { dg-error "'break' statement operand 'l4' does not refer to a containing named loop or 'switch'" }
      if (x == 8)
       l5:			// { dg-message "refers to label 'l5' labeling some other statement" }
	continue l5;		// { dg-error "'continue' statement operand 'l5' does not refer to a containing named loop" }
     l6:			// { dg-message "refers to label 'l6' labeling some other statement" }
      if (x == 9)
	break l6;		// { dg-error "'break' statement operand 'l6' does not refer to a containing named loop or 'switch'" }
     l7:			// { dg-message "refers to label 'l7' labeling some other statement" }
      if (x == 10)
	continue l7;		// { dg-error "'continue' statement operand 'l7' does not refer to a containing named loop" }
    }
 l2: l3: l4: l5: l6: l7: l7: l8: l9: l10: l11: l12: l13: l14: l15: l16:
  for (int i = 0; i < 2; ++i)
    {
      if (x == 1)
	break l7;
      if (x == 2)
	continue l7;
     l2:;
      if (x == 3)
	break l2;
      if (x == 4)
	continue l2;
     l3:			// { dg-message "refers to label 'l3' labeling some other statement" }
      {
	if (x == 5)
	  break l3;		// { dg-error "'break' statement operand 'l3' does not refer to a containing named loop or 'switch'" }
	if (x == 6)
	  continue l3;		// { dg-error "'continue' statement operand 'l3' does not refer to a containing named loop" }
      }
      if (x == 7)
       l4:			// { dg-message "refers to label 'l4' labeling some other statement" }
	break l4;		// { dg-error "'break' statement operand 'l4' does not refer to a containing named loop or 'switch'" }
      if (x == 8)
       l5:			// { dg-message "refers to label 'l5' labeling some other statement" }
	continue l5;		// { dg-error "'continue' statement operand 'l5' does not refer to a containing named loop" }
     l6:			// { dg-message "refers to label 'l6' labeling some other statement" }
      if (x == 9)
	break l6;		// { dg-error "'break' statement operand 'l6' does not refer to a containing named loop or 'switch'" }
     l7:			// { dg-message "refers to label 'l7' labeling some other statement" }
      if (x == 10)
	continue l7;		// { dg-error "'continue' statement operand 'l7' does not refer to a containing named loop" }
    }
  return true;
}

template <typename T>
bool
bar (T x)
{
 l1:;
  for (T i = 0; i < 2; ++i)
    {
      if (x == 1)
	break l1;		// { dg-error "'break' statement operand 'l1' does not refer to a containing named loop or 'switch'" }
      if (x == 2)
	continue l1;		// { dg-error "'continue' statement operand 'l1' does not refer to a containing named loop" }
     l2:;
      if (x == 3)
	break l2;		// { dg-error "'break' statement operand 'l2' does not refer to a containing named loop or 'switch'" }
      if (x == 4)
	continue l2;		// { dg-error "'continue' statement operand 'l2' does not refer to a containing named loop" }
     l3:
      {
	if (x == 5)
	  break l3;		// { dg-error "'break' statement operand 'l3' does not refer to a containing named loop or 'switch'" }
	if (x == 6)
	  continue l3;		// { dg-error "'continue' statement operand 'l3' does not refer to a containing named loop" }
      }
      if (x == 7)
       l4:
	break l4;		// { dg-error "'break' statement operand 'l4' does not refer to a containing named loop or 'switch'" }
      if (x == 8)
       l5:
	continue l5;		// { dg-error "'continue' statement operand 'l5' does not refer to a containing named loop" }
     l6:
      if (x == 9)
	break l6;		// { dg-error "'break' statement operand 'l6' does not refer to a containing named loop or 'switch'" }
     l7:
      if (x == 10)
	continue l7;		// { dg-error "'continue' statement operand 'l7' does not refer to a containing named loop" }
    }
 l2: l3: l4: l5: l6: l7: l7: l8:
  for (T i = 0; i < 2; ++i)
    {
      if (x == 1)
	break l7;
      if (x == 2)
	continue l7;
     l2:;
      if (x == 3)
	break l2;
      if (x == 4)
	continue l2;
     l3:			// { dg-message "refers to label 'l3' labeling some other statement" }
      {
	if (x == 5)
	  break l3;		// { dg-error "'break' statement operand 'l3' does not refer to a containing named loop or 'switch'" }
	if (x == 6)
	  continue l3;		// { dg-error "'continue' statement operand 'l3' does not refer to a containing named loop" }
      }
      if (x == 7)
       l4:			// { dg-message "refers to label 'l4' labeling some other statement" }
	break l4;		// { dg-error "'break' statement operand 'l4' does not refer to a containing named loop or 'switch'" }
      if (x == 8)
       l5:			// { dg-message "refers to label 'l5' labeling some other statement" }
	continue l5;		// { dg-error "'continue' statement operand 'l5' does not refer to a containing named loop" }
     l6:			// { dg-message "refers to label 'l6' labeling some other statement" }
      if (x == 9)
	break l6;		// { dg-error "'break' statement operand 'l6' does not refer to a containing named loop or 'switch'" }
     l7:			// { dg-message "refers to label 'l7' labeling some other statement" }
      if (x == 10)
	continue l7;		// { dg-error "'continue' statement operand 'l7' does not refer to a containing named loop" }
    }
 l2: l3: l4: l5: l6: l7: l7: l8: l9: l10: l11: l12: l13: l14: l15: l16:
  for (T i = 0; i < 2; ++i)
    {
      if (x == 1)
	break l7;
      if (x == 2)
	continue l7;
     l2:;
      if (x == 3)
	break l2;
      if (x == 4)
	continue l2;
     l3:			// { dg-message "refers to label 'l3' labeling some other statement" }
      {
	if (x == 5)
	  break l3;		// { dg-error "'break' statement operand 'l3' does not refer to a containing named loop or 'switch'" }
	if (x == 6)
	  continue l3;		// { dg-error "'continue' statement operand 'l3' does not refer to a containing named loop" }
      }
      if (x == 7)
       l4:			// { dg-message "refers to label 'l4' labeling some other statement" }
	break l4;		// { dg-error "'break' statement operand 'l4' does not refer to a containing named loop or 'switch'" }
      if (x == 8)
       l5:			// { dg-message "refers to label 'l5' labeling some other statement" }
	continue l5;		// { dg-error "'continue' statement operand 'l5' does not refer to a containing named loop" }
     l6:			// { dg-message "refers to label 'l6' labeling some other statement" }
      if (x == 9)
	break l6;		// { dg-error "'break' statement operand 'l6' does not refer to a containing named loop or 'switch'" }
     l7:			// { dg-message "refers to label 'l7' labeling some other statement" }
      if (x == 10)
	continue l7;		// { dg-error "'continue' statement operand 'l7' does not refer to a containing named loop" }
    }
  return true;
}

void
baz (int x)
{
  bar (x);
}
