/* { dg-do compile } */

extern float adj43asm[];
typedef union {
  float f;
  int i;
} fi_union;
double quantize_x34_x;
float *quantize_x34_xr34_orig;
int quantize_x34_i;
fi_union quantize_x34_fi;
int *quantize_x34_l3;
void quantize_x34() {
  while (quantize_x34_i--) {
    quantize_x34_x = quantize_x34_xr34_orig[3];
    quantize_x34_fi.f = quantize_x34_x;
    quantize_x34_fi.f = adj43asm[quantize_x34_fi.i];
    quantize_x34_l3[2] = quantize_x34_l3[3] = quantize_x34_fi.i;
    quantize_x34_l3 += 4;
    quantize_x34_xr34_orig += 4;
  }
}
