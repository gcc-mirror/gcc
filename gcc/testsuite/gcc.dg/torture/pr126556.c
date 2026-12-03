/* PR rtl-optimization/126556 */
/* { dg-do compile } */
/* { dg-additional-options "-w" } */

#include <stdint.h>
#define BITCAST(DST_TYPE, SRC_TYPE, VALUE)                                     \
    (union {                                                                   \
        SRC_TYPE src;                                                          \
        DST_TYPE dst                                                           \
    }){ VALUE }                                                                \
        .dst
typedef uint8_t v4u8 __attribute__((vector_size(4)));
typedef uint8_t fp_t_7(_Bool, uint16_t, uint32_t, void *);
void *f9_a3;
_Bool f9_c4()
{
    uint8_t v6;
    uint32_t bb8;
    v4u8 bc11;
    fp_t_7 fp13;
    bc11 = BITCAST(v4u8, uint32_t, bb8);
    v6 = bc11[3];
    bc11[(int8_t)v6 > 0] = v6;
    f9_a3 = &bc11;
    fp13(f9_c4, 1098, 8038, f9_a3);
}
