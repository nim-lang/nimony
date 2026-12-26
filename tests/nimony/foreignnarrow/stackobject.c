typedef struct { long long a, b; } S16;
typedef long long (*Cb)(long long, long long, long long, long long, long long,
                        long long, long long, S16, long long);
long long afterObject(long long a, long long b, long long c, long long d, long long e,
                      long long f, long long g, S16 s, long long k) {
  return g * 1000000 + s.a * 10000 + s.b * 100 + k;
}
long long callAfterObject(void *cb) {
  S16 s = {21, 22};
  return ((Cb)cb)(1, 2, 3, 4, 5, 6, 7, s, 9);
}
