/* Symbolic harness for the Smic scope (tests/smic/Smic.catala_fr).
   Checks that every date from 2019 on and every residence gets exactly one
   hourly minimum wage: a missing case ("no value") or an overlap ("conflict")
   makes the scope raise a Catala error, which owi reports as a trap. */
#include <owi.h>
#include <catala_runtime.h> /* the module headers need it first */

/* The module to test; smic_bug_harness.c sets them to Smic_bug. */
#ifndef SMIC_HEADER
#define SMIC_HEADER <Smic.h>
#define SMIC(x) Smic__##x
#endif
#include SMIC_HEADER

static SMIC(Smic_in) input;

static void *run(void) { return (void *)SMIC(smic)(&input); }

int main(void) {
  catala_init();

  long year = owi_named_long("year");
  long month = owi_named_long("month");
  long day = owi_named_long("day");
  long residence = owi_named_long("residence");

  /* Input check of the scope: date_courante >= 2019-01-01 */
  owi_assume(year >= 2019 && year <= 2026);
  owi_assume(month >= 1 && month <= 12);
  owi_assume(day >= 1 && day <= 28); /* always a valid date */
  /* France.Collectivite has 9 cases (Guadeloupe .. Mayotte) */
  owi_assume(residence >= 0 && residence <= 8);

  France__Collectivite *r = catala_malloc(sizeof(*r));
  r->code = residence;
  input.SMIC(date_courante_in) = catala_new_date(year, month, day);
  input.SMIC(residence_in) = r;

  /* A Catala error longjmps, which traps in owi. */
  catala_do(run);
  return 0;
}
