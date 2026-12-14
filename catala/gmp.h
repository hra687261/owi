/* Minimal GMP replacement for running Catala's C runtime under owi.
   Integers are int64_t. Paths whose computations overflow 64 bits are not
   explored (owi_assume), so results hold for the inputs that fit. */
#ifndef OWI_GMP_SHIM_H
#define OWI_GMP_SHIM_H
#include <owi.h>
#include <limits.h>
#include <stdint.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct { int64_t v; } __mpz_struct;
typedef __mpz_struct mpz_t[1];
typedef __mpz_struct *mpz_ptr;
typedef const __mpz_struct *mpz_srcptr;
typedef struct { __mpz_struct num, den; } __mpq_struct;
typedef __mpq_struct mpq_t[1];
typedef __mpq_struct *mpq_ptr;
typedef const __mpq_struct *mpq_srcptr;

#define mpq_numref(q) (&(q)->num)
#define mpq_denref(q) (&(q)->den)

static inline int64_t gmp_shim_chk(int ovf, int64_t r) {
  owi_assume(!ovf);
  return r;
}
static inline int64_t z_add(int64_t a, int64_t b) { int64_t r; return gmp_shim_chk(__builtin_add_overflow(a, b, &r), r); }
static inline int64_t z_sub(int64_t a, int64_t b) { int64_t r; return gmp_shim_chk(__builtin_sub_overflow(a, b, &r), r); }
static inline int64_t z_mul(int64_t a, int64_t b) { int64_t r; return gmp_shim_chk(__builtin_mul_overflow(a, b, &r), r); }
static inline int64_t z_abs(int64_t a) { return a < 0 ? z_sub(0, a) : a; }
static inline int64_t z_gcd(int64_t a, int64_t b) {
  a = z_abs(a); b = z_abs(b);
  while (b) { int64_t t = a % b; a = b; b = t; }
  return a;
}

static inline void mp_set_memory_functions(void *(*a)(size_t), void *(*r)(void *, size_t, size_t), void (*f)(void *, size_t)) { (void)a; (void)r; (void)f; }

static inline void mpz_init(mpz_ptr z) { z->v = 0; }
static inline void mpz_clear(mpz_ptr z) { (void)z; }
static inline void mpz_set(mpz_ptr r, mpz_srcptr a) { r->v = a->v; }
static inline void mpz_set_si(mpz_ptr r, long a) { r->v = a; }
static inline void mpz_set_ui(mpz_ptr r, unsigned long a) { r->v = (int64_t)a; }
static inline void mpz_init_set(mpz_ptr r, mpz_srcptr a) { r->v = a->v; }
static inline void mpz_init_set_ui(mpz_ptr r, unsigned long a) { r->v = (int64_t)a; }
static inline long mpz_get_si(mpz_srcptr a) { return (long)a->v; }
static inline unsigned long mpz_get_ui(mpz_srcptr a) { return (unsigned long)a->v; }
static inline int mpz_fits_slong_p(mpz_srcptr a) { return a->v >= LONG_MIN && a->v <= LONG_MAX; }
static inline int mpz_fits_ulong_p(mpz_srcptr a) { return a->v >= 0 && (uint64_t)a->v <= ULONG_MAX; }
static inline int mpz_sgn(mpz_srcptr a) { return (a->v > 0) - (a->v < 0); }
static inline int mpz_cmp(mpz_srcptr a, mpz_srcptr b) { return (a->v > b->v) - (a->v < b->v); }
static inline void mpz_abs(mpz_ptr r, mpz_srcptr a) { r->v = z_abs(a->v); }
static inline void mpz_neg(mpz_ptr r, mpz_srcptr a) { r->v = z_sub(0, a->v); }
static inline void mpz_add(mpz_ptr r, mpz_srcptr a, mpz_srcptr b) { r->v = z_add(a->v, b->v); }
static inline void mpz_add_ui(mpz_ptr r, mpz_srcptr a, unsigned long b) { r->v = z_add(a->v, (int64_t)b); }
static inline void mpz_sub(mpz_ptr r, mpz_srcptr a, mpz_srcptr b) { r->v = z_sub(a->v, b->v); }
static inline void mpz_mul(mpz_ptr r, mpz_srcptr a, mpz_srcptr b) { r->v = z_mul(a->v, b->v); }
static inline void mpz_mul_si(mpz_ptr r, mpz_srcptr a, long b) { r->v = z_mul(a->v, b); }
static inline void mpz_mul_ui(mpz_ptr r, mpz_srcptr a, unsigned long b) { r->v = z_mul(a->v, (int64_t)b); }
static inline void mpz_pow_ui(mpz_ptr r, mpz_srcptr a, unsigned long e) {
  int64_t x = 1;
  while (e--) x = z_mul(x, a->v);
  r->v = x;
}
/* truncating division (rounds towards zero) */
static inline void mpz_tdiv_q(mpz_ptr q, mpz_srcptr n, mpz_srcptr d) {
  if (d->v == 0) __builtin_trap();
  q->v = n->v / d->v;
}
static inline void mpz_tdiv_qr(mpz_ptr q, mpz_ptr r, mpz_srcptr n, mpz_srcptr d) {
  if (d->v == 0) __builtin_trap();
  int64_t nv = n->v, dv = d->v;
  q->v = nv / dv; r->v = nv % dv;
}
static inline unsigned long mpz_tdiv_qr_ui(mpz_ptr q, mpz_ptr r, mpz_srcptr n, unsigned long d) {
  mpz_t dz; dz->v = (int64_t)d;
  mpz_tdiv_qr(q, r, n, dz);
  return (unsigned long)z_abs(r->v);
}
/* floor division (rounds towards -inf) */
static inline void mpz_fdiv_q(mpz_ptr q, mpz_srcptr n, mpz_srcptr d) {
  if (d->v == 0) __builtin_trap();
  int64_t nv = n->v, dv = d->v, qv = nv / dv;
  if ((nv % dv != 0) && ((nv < 0) != (dv < 0))) qv--;
  q->v = qv;
}
static inline int mpz_set_str(mpz_ptr r, const char *s, int base) {
  (void)base;
  r->v = strtoll(s, NULL, 10);
  return 0;
}

static inline void mpq_canonicalize(mpq_ptr q) {
  if (q->den.v == 0) __builtin_trap();
  if (q->den.v < 0) { q->num.v = z_sub(0, q->num.v); q->den.v = z_sub(0, q->den.v); }
  int64_t g = z_gcd(q->num.v, q->den.v);
  if (g > 1) { q->num.v /= g; q->den.v /= g; }
  if (q->num.v == 0) q->den.v = 1;
}
static inline void mpq_init(mpq_ptr q) { q->num.v = 0; q->den.v = 1; }
static inline void mpq_clear(mpq_ptr q) { (void)q; }
static inline void mpq_set(mpq_ptr r, mpq_srcptr a) { *r = *a; }
static inline void mpq_set_z(mpq_ptr r, mpz_srcptr a) { r->num.v = a->v; r->den.v = 1; }
static inline int mpq_sgn(mpq_srcptr a) { return mpz_sgn(&a->num); }
static inline void mpq_neg(mpq_ptr r, mpq_srcptr a) { r->num.v = z_sub(0, a->num.v); r->den.v = a->den.v; }
static inline void mpq_add(mpq_ptr r, mpq_srcptr a, mpq_srcptr b) {
  int64_t n = z_add(z_mul(a->num.v, b->den.v), z_mul(b->num.v, a->den.v));
  int64_t d = z_mul(a->den.v, b->den.v);
  r->num.v = n; r->den.v = d; mpq_canonicalize(r);
}
static inline void mpq_sub(mpq_ptr r, mpq_srcptr a, mpq_srcptr b) {
  int64_t n = z_sub(z_mul(a->num.v, b->den.v), z_mul(b->num.v, a->den.v));
  int64_t d = z_mul(a->den.v, b->den.v);
  r->num.v = n; r->den.v = d; mpq_canonicalize(r);
}
static inline void mpq_mul(mpq_ptr r, mpq_srcptr a, mpq_srcptr b) {
  int64_t n = z_mul(a->num.v, b->num.v), d = z_mul(a->den.v, b->den.v);
  r->num.v = n; r->den.v = d; mpq_canonicalize(r);
}
static inline void mpq_div(mpq_ptr r, mpq_srcptr a, mpq_srcptr b) {
  if (b->num.v == 0) __builtin_trap();
  int64_t n = z_mul(a->num.v, b->den.v), d = z_mul(a->den.v, b->num.v);
  r->num.v = n; r->den.v = d; mpq_canonicalize(r);
}
static inline int mpq_cmp(mpq_srcptr a, mpq_srcptr b) {
  int64_t l = z_mul(a->num.v, b->den.v), r = z_mul(b->num.v, a->den.v);
  return (l > r) - (l < r);
}
static inline int mpq_equal(mpq_srcptr a, mpq_srcptr b) {
  return a->num.v == b->num.v && a->den.v == b->den.v;
}
static inline int mpq_set_str(mpq_ptr r, const char *s, int base) {
  (void)base;
  char *end;
  r->num.v = strtoll(s, &end, 10);
  r->den.v = (*end == '/') ? strtoll(end + 1, NULL, 10) : 1;
  mpq_canonicalize(r);
  return 0;
}

/* Printing of GMP values is not supported: output is dropped. */
static inline int gmp_vprintf(const char *f, va_list a) { (void)f; (void)a; return 0; }
static inline int gmp_vfprintf(FILE *o, const char *f, va_list a) { (void)o; (void)f; (void)a; return 0; }
static inline int gmp_snprintf(char *s, size_t n, const char *f, ...) {
  (void)f; if (n > 0) s[0] = 0; return 0;
}
static inline int gmp_vasprintf(char **s, const char *f, va_list a) {
  (void)f; (void)a; *s = calloc(1, 1); return 0;
}
#endif
