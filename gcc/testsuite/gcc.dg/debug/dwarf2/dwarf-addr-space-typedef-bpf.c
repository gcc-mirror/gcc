/* The BPF side of dwarf-addr-space-typedef.c: a typedef of a type in the
   arena address space keeps its DW_TAG_typedef.

   The address space is recorded on the pointer as DW_AT_address_class
   and so is not one of the qualifiers a type variant is looked up by.
   Looking the variant up without it must not land on a variant the
   typedef does not name, or the typedef is lost: the aggregate ones
   below then point straight at "struct node", and the base type one
   comes out as a second DW_TAG_base_type carrying the typedef's name.

   No -fno-eliminate-unused-debug-types here: an unreferenced typedef
   DIE would be pruned, so a DIE surviving is what shows it is still
   referenced.  */

/* { dg-do compile { target { bpf-*-* } } } */
/* { dg-require-effective-target bpf_arena } */
/* { dg-options "-gdwarf-4 -dA" } */

struct node { int v; };

typedef struct node plain_t;
typedef struct node __arena arena_t;
typedef unsigned int __arena arena_uint_t;

plain_t *p;
arena_t *a;
arena_t  d;
arena_uint_t *u;

/* Without the fix only "plain_t" is left.

   The name patterns accept either the strp form
   (DW_AT_name: "arena_t") or the inline-string form
   ("arena_t\0" ... DW_AT_name).  Which one is emitted depends on
   whether the build detected an assembler that pools debug strings,
   so a pattern fixed to one of them passes or fails by build
   configuration rather than by what the compiler got right.  */
/* { dg-final { scan-assembler-times "DIE \\(0x\[0-9a-f\]+\\) DW_TAG_typedef" 3 } } */
/* { dg-final { scan-assembler {(?n)( DW_AT_name: "plain_t"|"plain_t..".* DW_AT_name)} } } */
/* { dg-final { scan-assembler {(?n)( DW_AT_name: "arena_t"|"arena_t..".* DW_AT_name)} } } */
/* { dg-final { scan-assembler {(?n)( DW_AT_name: "arena_uint_t"|"arena_uint_t..".* DW_AT_name)} } } */
/* { dg-final { scan-assembler "DW_AT_address_class" } } */

/* An address space qualified type that no typedef names is unaffected,
   and still shares the DIE of its unqualified variant.  */
/* { dg-final { scan-assembler-times "DIE \\(0x\[0-9a-f\]+\\) DW_TAG_base_type" 2 } } */
