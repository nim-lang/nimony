int narrowNeg(int a) { return -10000 + a; }
long long callNarrowCb(long long (*f)(int, signed char)) { return f(-5, -3); }
typedef int (*NegFn)(int);
NegFn narrowNegPtr(void) { return narrowNeg; }
