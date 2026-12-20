// Compile with the system C compiler so the register and stack layout is
// checked independently of the runtime's signature planner.
#include <errno.h>
#include <pthread.h>
#include <stdarg.h>
#include <stdint.h>

long words8(long a, long b, long c, long d, long e, long f, long g, long h) {
  return a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h;
}
long identity_word(long a) { return a; }
long with_errno(int n) { errno = n; return -1; }
int promoted(int n, ...) {
  va_list args;
  va_start(args, n);
  int a = va_arg(args, int);
  double b = va_arg(args, double);
  int c = va_arg(args, int);
  va_end(args);
  return n + a + (int)(b * 4) + c;
}
typedef struct { float x, y, z; } Triple;
typedef struct { long x, y; } Pair;
typedef struct { long x, y, z; } Big;
Triple rotate(Triple v) { return (Triple){v.y, v.z, v.x}; }
Big adjust(Big v) { v.x++; v.z--; return v; }
long spill(long a, long b, long c, long d, long e, long f, long g,
           Pair p, int8_t i, int16_t j, long k) {
  return a+b+c+d+e+f+g + 2*p.x + 3*p.y + i + j + k;
}
double spill_fp(float a, float b, float c, float d, float e, float f, float g,
                Triple t, float h, double i) {
  return a+b+c+d+e+f+g + t.x + t.y + t.z + h + i;
}
double roundtrip(Triple (*f)(Triple)) {
  Triple v = f((Triple){1, 2, 3});
  return v.x + v.y*10 + v.z*100;
}
long callback_big(Big (*f)(Big)) {
  Big v = f((Big){33, 9, -5});
  return v.x + v.y*10 + v.z*100;
}
typedef long (*Callback)(long);
typedef struct { Callback f; long result; } Job;
static void *worker(void *p) {
  Job *job = p;
  job->result = job->f(41);
  return NULL;
}
long call_worker(Callback f) {
  Job job = {f, -1};
  pthread_t thread;
  if (pthread_create(&thread, NULL, worker, &job)) return -2;
  if (pthread_join(thread, NULL)) return -3;
  return job.result;
}
