/* PR target/128483 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O3 -march=x86-64-v4 -fdump-rtl-x86_cse" } */

/* Reduced from zstd (ZSTD_RowFindBestMatch with ZSTD_count inlined on
   both sides of an if/else).  The two {8, ...} broadcasts are in the
   exits of the two vectorized match loops.  Neither is redundant, so
   both must stay where they are rather than be merged into one at
   their nearest common dominator, the candidate loop header, which
   runs more often than both exits together.  */

#include <stddef.h>
#include <string.h>

typedef unsigned char BYTE;

static inline size_t
read64 (const void *p)
{
  size_t v;
  memcpy (&v, p, sizeof v);
  return v;
}

static inline unsigned
read32 (const void *p)
{
  unsigned v;
  memcpy (&v, p, sizeof v);
  return v;
}

static inline __attribute__ ((always_inline)) size_t
count (const BYTE *pIn, const BYTE *pMatch, const BYTE *const pInLimit)
{
  const BYTE *const pStart = pIn;
  const BYTE *const pInLoopLimit = pInLimit - (sizeof (size_t) - 1);

  if (pIn < pInLoopLimit)
    {
      {
	size_t const diff = read64 (pMatch) ^ read64 (pIn);
	if (diff)
	  return __builtin_ctzll (diff) >> 3;
      }
      pIn += sizeof (size_t);
      pMatch += sizeof (size_t);
      while (pIn < pInLoopLimit)
	{
	  size_t const diff = read64 (pMatch) ^ read64 (pIn);
	  if (!diff)
	    {
	      pIn += sizeof (size_t);
	      pMatch += sizeof (size_t);
	      continue;
	    }
	  pIn += __builtin_ctzll (diff) >> 3;
	  return (size_t) (pIn - pStart);
	}
    }
  if (pIn < pInLimit - 3 && read32 (pMatch) == read32 (pIn))
    {
      pIn += 4;
      pMatch += 4;
    }
  if (pIn < pInLimit && *pMatch == *pIn)
    pIn++;
  return (size_t) (pIn - pStart);
}

size_t
find_best (const BYTE *ip, const BYTE *iLimit, const BYTE *base,
	   const BYTE *dictBase, const unsigned *matchBuffer,
	   size_t numMatches, unsigned dictLimit, int extDict, size_t ml,
	   size_t *offset)
{
  for (size_t currMatch = 0; currMatch < numMatches; ++currMatch)
    {
      unsigned const matchIndex = matchBuffer[currMatch];
      size_t currentMl = 0;

      if (!extDict || matchIndex >= dictLimit)
	{
	  const BYTE *const match = base + matchIndex;
	  if (read32 (match + ml - 3) == read32 (ip + ml - 3))
	    currentMl = count (ip, match, iLimit);
	}
      else
	{
	  const BYTE *const match = dictBase + matchIndex;
	  if (read32 (match) == read32 (ip))
	    currentMl = count (ip + 4, match + 4, iLimit) + 4;
	}

      if (currentMl > ml)
	{
	  ml = currentMl;
	  *offset = currMatch;
	  if (ip + currentMl == iLimit)
	    break;
	}
    }
  return ml;
}

/* { dg-final { scan-rtl-dump-not "Place:" "x86_cse" } } */
