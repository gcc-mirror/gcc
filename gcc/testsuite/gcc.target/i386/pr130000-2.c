/* PR target/130000 */
/* { dg-do compile { target int128 } } */
/* The MS ABI returns __int128 in memory.  */
/* { dg-options "-Os -mapxf -mno-sse -mabi=sysv -masm=att" } */

typedef unsigned __int128 D;
typedef volatile D V;
#define LO ((D) -1 >> 64)
#define HI (~LO)

D and_lo (V *v) { return *v & LO; }
D and_hi (V *v) { return *v & HI; }
D ior_lo (V *v) { return *v | LO; }
D ior_hi (V *v) { return *v | HI; }
D ins_hi (V *v, unsigned long long x) { return (*v & LO) | (D) x << 64; }
D ins_lo (V *v, unsigned long long x) { return (*v & HI) | x; }

/* The overflow result is only dead in RTL: __clear_cache expands to
   nothing.  */
#define ADD(name, T) \
void name (T *p) \
{ \
  T r; \
  if (__builtin_add_overflow (*(volatile T *) p, (T) 9 << 64, &r)) \
    __builtin___clear_cache ((char *) p, (char *) p); \
  *p = r; \
}

ADD (addv, __int128)
ADD (addc, D)

/* Each function reads the low and the high half of its argument once.  */
/* { dg-final { scan-assembler-times {(?n)^\t(?!mov.*, \().*[\t ]\(%[er](?![bs]p)\w+\)} 8 } } */
/* { dg-final { scan-assembler-times {(?n)^\t(?!mov.*, 8\().*[\t ]8\(%[er](?![bs]p)\w+\)} 8 } } */
