// { dg-do compile }
// { dg-options "-gdwarf-4 -fdebug-types-section -dA" }

union U { struct S { int x; } s; int i; };
union V { struct S { int x; } s; int i; };
U u;
V v;

// { dg-final { scan-assembler-times "DIE \\(\[^\n\]*\\) DW_TAG_type_unit" 4 } }
