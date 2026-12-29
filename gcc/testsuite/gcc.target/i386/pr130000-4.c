/* PR target/130000 */
/* { dg-do compile } */
/* { dg-options "-O2 -mno-sse -masm=att" } */

#ifdef __SIZEOF_INT128__
typedef unsigned __int128 D;
#else
typedef unsigned long long D;
#endif
typedef volatile D V;
#define BITS (sizeof (D) * 4)
#define LO ((D) -1 >> BITS)

/* Only the stores are volatile.  The first one of dse is not dead.  In and
   and ior, one half is constant, so the store does not need to read it.  In
   and_id and ior_id, one half does not change, but it has to be stored.  */

void dse (D *p) { *(V *) p = *p & ((D) 3 << BITS | 5); *(V *) p = 1; }
void and (D *p) { *(V *) p = *p & 5; }
void ior (D *p) { *(V *) p = *p | LO | (D) 5 << BITS; }
void and_id (D *p) { *(V *) p = *p & ~(D) 5; }
void ior_id (D *p) { *(V *) p = *p | 5; }

/* { dg-final { scan-assembler-times {(?n)^\t.*[\t ]\(%[er](?![bs]p)\w+\)$} 6 } } */
/* { dg-final { scan-assembler-times {(?n)^\t.*[\t ][48]\(%[er](?![bs]p)\w+\)$} 6 } } */
/* { dg-final { scan-assembler-not {(?n)^\t(?:and[lq]\t\$0|or[lq]\t\$-1), [48]?\(} } } */
