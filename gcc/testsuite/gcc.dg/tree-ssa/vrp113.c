/* PR tree-optimization/80603 */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-vrp1 -fdisable-tree-evrp -fdisable-tree-ethread" } */

/* Early threading and VRP can remove the switch before switch conversion, so
   disable them to force a load from the CSWTCH table.  VRP1 must then use
   the index range [0, 1], to see that every reachable element is 3.  */

int f(int a) {
    switch (a & 1) {
      case 0:
      case 1: return  3;
      case 2: return  5;
      case 3: return  7;
      case 4: return 11;
      case 5: return 13;
      case 6: return 17;
      case 7: return 19;
    }
}

/* { dg-final { scan-tree-dump "return 3;" "vrp1" } } */
/* { dg-final { scan-tree-dump-times "return " 1 "vrp1" } } */
