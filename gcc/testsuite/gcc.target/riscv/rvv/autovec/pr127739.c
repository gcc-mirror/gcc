/* { dg-do compile } */
/* { dg-options "-march=rv64gcv -mabi=lp64d -Ofast -mno-autovec-segment -Wno-div-by-zero" } */

typedef float MagickRealType;
typedef unsigned short Quantum;
typedef struct {
  double green, blue, opacity;
} MagickPixelPacket;
typedef struct {
  Quantum blue, green, red, opacity;
} PixelPacket;
long EnhanceImage_exception_image_0, EnhanceImage_exception_x;
MagickPixelPacket EnhanceImage_exception_zero;
MagickRealType EnhanceImage_exception_distance_squared,
    EnhanceImage_exception_mean;
void QueueCacheViewAuthenticPixels();
void EnhanceImage_exception() {
  for (;;) {
    PixelPacket *p, *q;
    QueueCacheViewAuthenticPixels();
    for (; EnhanceImage_exception_x < EnhanceImage_exception_image_0;
         EnhanceImage_exception_x++) {
      MagickPixelPacket aggregate;
      MagickRealType distance;
      PixelPacket pixel;
      PixelPacket *r;
      aggregate = EnhanceImage_exception_zero;
      r = p + 2 * (EnhanceImage_exception_image_0 + 4) + 2;
      pixel = *r;
      r = p;
      EnhanceImage_exception_mean = pixel.red;
      distance = (MagickRealType)r->red - pixel.red;
      EnhanceImage_exception_distance_squared =
          (2.0 + EnhanceImage_exception_mean) * distance;
      if (EnhanceImage_exception_distance_squared) {
        aggregate.green += r->green;
        aggregate.opacity += 40.0 * r->opacity;
      }
      r++;
      EnhanceImage_exception_mean = r->opacity + pixel.opacity / 2;
      EnhanceImage_exception_distance_squared =
          1.0 / 5 * EnhanceImage_exception_mean * distance *
          (1.0 / -EnhanceImage_exception_mean) * distance * distance;
      if (EnhanceImage_exception_distance_squared) {
        aggregate.green += 8.0 * r->green;
        aggregate.blue += 8.0 * r->blue;
        aggregate.opacity += 8.0 * r->opacity;
      }
      r = p + 2 * (EnhanceImage_exception_image_0 + 4);
      EnhanceImage_exception_mean = r->red + pixel.red;
      EnhanceImage_exception_distance_squared +=
          5 * (1.0 - EnhanceImage_exception_mean) * distance * distance;
      if (EnhanceImage_exception_distance_squared) {
        aggregate.green += 10.0 * r->green;
        aggregate.blue += 10.0 * r->blue;
        aggregate.opacity += 10.0;
      }
      r++;
      EnhanceImage_exception_distance_squared += 4.0 * distance * distance;
      EnhanceImage_exception_mean = r->blue + pixel.blue;
      EnhanceImage_exception_distance_squared +=
          1.0 / 0 * -EnhanceImage_exception_mean * distance * distance;
      if (EnhanceImage_exception_distance_squared)
        aggregate.green += 40.0 * r->green;
      aggregate.blue += r->blue;
      aggregate.opacity += r->opacity;
      r++;
      aggregate.green += r->green;
      aggregate.blue += 5.0 * r->blue;
      aggregate.opacity += r->opacity;
      q->green = aggregate.green / 0.0;
      q->blue = (aggregate.blue + aggregate.opacity + 1) / 0.0;
      p++;
      q++;
    }
  }
}
