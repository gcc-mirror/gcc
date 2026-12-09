/* { dg-do compile } */
/* { dg-additional-options "-fvect-cost-model=dynamic" } */

#include <stdint.h>

#define ROTL(a, n) (((a) << (n)) | (((a) & 0xffffffffu) >> (32 - (n))))

#define F(b, c, d) ((((c) ^ (d)) & (b)) ^ (d))
#define G(b, c, d) ((((b) ^ (c)) & (d)) ^ (c))
#define H(b, c, d) ((b) ^ (c) ^ (d))
#define I(b, c, d) (((~(d)) | (b)) ^ (c))

#define R0(a, b, c, d, k, s, t) { a += ((k) + (t) + F ((b), (c), (d))); a = ROTL (a, s); a += b; }
#define R1(a, b, c, d, k, s, t) { a += ((k) + (t) + G ((b), (c), (d))); a = ROTL (a, s); a += b; }
#define R2(a, b, c, d, k, s, t) { a += ((k) + (t) + H ((b), (c), (d))); a = ROTL (a, s); a += b; }
#define R3(a, b, c, d, k, s, t) { a += ((k) + (t) + I ((b), (c), (d))); a = ROTL (a, s); a += b; }

static inline uint32_t
ld (const unsigned char *p)
{
  return (uint32_t) p[0] | ((uint32_t) p[1] << 8) | ((uint32_t) p[2] << 16)
	 | ((uint32_t) p[3] << 24);
}

void
md5_blocks (uint32_t st[4], const void *in, unsigned long n)
{
  const unsigned char *p = in;
  uint32_t A = st[0], B = st[1], C = st[2], D = st[3];
  uint32_t X0, X1, X2, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15;

  for (; n--; p += 64)
    {
      X0 = ld (p);
      X1 = ld (p + 4);
      R0 (A, B, C, D, X0, 7, 0xd76aa478u);
      X2 = ld (p + 8);
      R0 (D, A, B, C, X1, 12, 0xe8c7b756u);
      X3 = ld (p + 12);
      R0 (C, D, A, B, X2, 17, 0x242070dbu);
      X4 = ld (p + 16);
      R0 (B, C, D, A, X3, 22, 0xc1bdceeeu);
      X5 = ld (p + 20);
      R0 (A, B, C, D, X4, 7, 0xf57c0fafu);
      X6 = ld (p + 24);
      R0 (D, A, B, C, X5, 12, 0x4787c62au);
      X7 = ld (p + 28);
      R0 (C, D, A, B, X6, 17, 0xa8304613u);
      X8 = ld (p + 32);
      R0 (B, C, D, A, X7, 22, 0xfd469501u);
      X9 = ld (p + 36);
      R0 (A, B, C, D, X8, 7, 0x698098d8u);
      X10 = ld (p + 40);
      R0 (D, A, B, C, X9, 12, 0x8b44f7afu);
      X11 = ld (p + 44);
      R0 (C, D, A, B, X10, 17, 0xffff5bb1u);
      X12 = ld (p + 48);
      R0 (B, C, D, A, X11, 22, 0x895cd7beu);
      X13 = ld (p + 52);
      R0 (A, B, C, D, X12, 7, 0x6b901122u);
      X14 = ld (p + 56);
      R0 (D, A, B, C, X13, 12, 0xfd987193u);
      X15 = ld (p + 60);
      R0 (C, D, A, B, X14, 17, 0xa679438eu);
      R0 (B, C, D, A, X15, 22, 0x49b40821u);

      R1 (A, B, C, D, X1, 5, 0xf61e2562u);
      R1 (D, A, B, C, X6, 9, 0xc040b340u);
      R1 (C, D, A, B, X11, 14, 0x265e5a51u);
      R1 (B, C, D, A, X0, 20, 0xe9b6c7aau);
      R1 (A, B, C, D, X5, 5, 0xd62f105du);
      R1 (D, A, B, C, X10, 9, 0x02441453u);
      R1 (C, D, A, B, X15, 14, 0xd8a1e681u);
      R1 (B, C, D, A, X4, 20, 0xe7d3fbc8u);
      R1 (A, B, C, D, X9, 5, 0x21e1cde6u);
      R1 (D, A, B, C, X14, 9, 0xc33707d6u);
      R1 (C, D, A, B, X3, 14, 0xf4d50d87u);
      R1 (B, C, D, A, X8, 20, 0x455a14edu);
      R1 (A, B, C, D, X13, 5, 0xa9e3e905u);
      R1 (D, A, B, C, X2, 9, 0xfcefa3f8u);
      R1 (C, D, A, B, X7, 14, 0x676f02d9u);
      R1 (B, C, D, A, X12, 20, 0x8d2a4c8au);

      R2 (A, B, C, D, X5, 4, 0xfffa3942u);
      R2 (D, A, B, C, X8, 11, 0x8771f681u);
      R2 (C, D, A, B, X11, 16, 0x6d9d6122u);
      R2 (B, C, D, A, X14, 23, 0xfde5380cu);
      R2 (A, B, C, D, X1, 4, 0xa4beea44u);
      R2 (D, A, B, C, X4, 11, 0x4bdecfa9u);
      R2 (C, D, A, B, X7, 16, 0xf6bb4b60u);
      R2 (B, C, D, A, X10, 23, 0xbebfbc70u);
      R2 (A, B, C, D, X13, 4, 0x289b7ec6u);
      R2 (D, A, B, C, X0, 11, 0xeaa127fau);
      R2 (C, D, A, B, X3, 16, 0xd4ef3085u);
      R2 (B, C, D, A, X6, 23, 0x04881d05u);
      R2 (A, B, C, D, X9, 4, 0xd9d4d039u);
      R2 (D, A, B, C, X12, 11, 0xe6db99e5u);
      R2 (C, D, A, B, X15, 16, 0x1fa27cf8u);
      R2 (B, C, D, A, X2, 23, 0xc4ac5665u);

      R3 (A, B, C, D, X0, 6, 0xf4292244u);
      R3 (D, A, B, C, X7, 10, 0x432aff97u);
      R3 (C, D, A, B, X14, 15, 0xab9423a7u);
      R3 (B, C, D, A, X5, 21, 0xfc93a039u);
      R3 (A, B, C, D, X12, 6, 0x655b59c3u);
      R3 (D, A, B, C, X3, 10, 0x8f0ccc92u);
      R3 (C, D, A, B, X10, 15, 0xffeff47du);
      R3 (B, C, D, A, X1, 21, 0x85845dd1u);
      R3 (A, B, C, D, X8, 6, 0x6fa87e4fu);
      R3 (D, A, B, C, X15, 10, 0xfe2ce6e0u);
      R3 (C, D, A, B, X6, 15, 0xa3014314u);
      R3 (B, C, D, A, X13, 21, 0x4e0811a1u);
      R3 (A, B, C, D, X4, 6, 0xf7537e82u);
      R3 (D, A, B, C, X11, 10, 0xbd3af235u);
      R3 (C, D, A, B, X2, 15, 0x2ad7d2bbu);
      R3 (B, C, D, A, X9, 21, 0xeb86d391u);

      A = st[0] += A;
      B = st[1] += B;
      C = st[2] += C;
      D = st[3] += D;
    }
}

/* { dg-final { scan-tree-dump-not "optimized: basic block" "slp1" } } */
