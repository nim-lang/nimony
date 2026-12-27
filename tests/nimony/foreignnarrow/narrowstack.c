/* The ninth argument is on the stack, and its eight bytes there are what `raw`
   says: the callee may read only the low ones. */
typedef long long (*Cb)(long long, long long, long long, long long, long long,
                        long long, long long, long long, long long);
long long callWithRaw(void *cb, long long raw) {
  return ((Cb)cb)(1, 2, 3, 4, 5, 6, 7, 8, raw);
}
