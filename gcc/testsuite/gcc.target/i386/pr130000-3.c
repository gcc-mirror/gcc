/* PR target/130000 */
/* { dg-do compile } */
/* { dg-options "-Os -mno-sse -masm=att" } */

#ifdef __SIZEOF_INT128__
typedef unsigned __int128 D;
#else
typedef unsigned long long D;
#endif
typedef volatile D V;
#define LO ((D) -1 >> (sizeof (D) * 4))
#define HI (~LO)

void and_lo (V *v) { *v &= LO; }
void and_hi (V *v) { *v &= HI; }
void ior_lo (V *v) { *v |= LO; }
void ior_hi (V *v) { *v |= HI; }
void xor_lo (V *v) { *v ^= LO; }
void xor_hi (V *v) { *v ^= HI; }
void add (V *v) { *v += HI; }
void neg (V *v) { *v = -*v; }
int eq (V *v) { return *v == *v; }

/* eq reads each half of *v twice, the others once: 10 insns that access a
   half are not plain stores ...  */
/* { dg-final { scan-assembler-times {(?n)^\t(?!mov.*, \().*[\t ]\(%[er](?![bs]p)\w+\)} 10 } } */
/* { dg-final { scan-assembler-times {(?n)^\t(?!mov.*, [48]\().*[\t ][48]\(%[er](?![bs]p)\w+\)} 10 } } */
/* ... and all but eq write each half once.  */
/* { dg-final { scan-assembler-times {(?n)^\t.*[\t ]\(%[er](?![bs]p)\w+\)$} 8 } } */
/* { dg-final { scan-assembler-times {(?n)^\t.*[\t ][48]\(%[er](?![bs]p)\w+\)$} 8 } } */
