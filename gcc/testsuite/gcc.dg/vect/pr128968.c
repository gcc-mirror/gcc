/* { dg-do compile } */
/* { dg-require-effective-target vect_int } */

void square(float* arr, int start, int limit, unsigned offset) {
    for (int j = start; j < limit; j++) {
        int t = j+offset;
        arr[t] += arr[t];
    }
}

/* { dg-final { scan-tree-dump "vectorized 1 loops in function" "vect" } } */
/* { dg-final { scan-tree-dump "adding no-wrap assumption" "vect" { target { ! ilp32 } } } } */
