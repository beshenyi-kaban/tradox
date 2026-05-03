# Architecture notes

## Process boundary

`tradox` is a *batch-only* subsystem.  All inputs arrive as flat files
on a GDG (LCAREQ, LCPREQ, FXFEED, SDNDLT) and all outputs leave as flat
files (GLOUT, MTOUT, PRTOUT) consumed by downstream systems (GL engine,
SWIFT FIN gateway, print spool).  There is no online (CICS) component.

## Data ownership

| Resource         | Writer       | Readers                       |
|------------------|--------------|-------------------------------|
| LCMAST (KSDS)    | LCISSUE,     | LCPRES, LCDRAW, FEEACC, AGING |
|                  | LCAMEND,     |                               |
|                  | LCDRAW,      |                               |
|                  | FEEACC       |                               |
| LCDRAW (KSDS)    | LCPRES,      | LCDRAW                        |
|                  | LCDRAW       |                               |
| LCEVT  (ESDS)    | LCISSUE,     | (audit-only)                  |
|                  | LCAMEND      |                               |
| OFAC   (KSDS)    | OFACLOAD     | OFACCHK                       |
| CCY    (KSDS)    | FXLOAD       | FXCONV                        |
| GLOUT  (QSAM)    | GLPOST       | GL engine                     |
| MTOUT  (QSAM)    | MT*GN        | SWIFT FIN gateway             |

## Restartability

All KSDS updates are idempotent on natural keys (LC-NUMBER), so a
restart of any program after a partial failure replays cleanly.  GLOUT
and MTOUT are append-only; downstream dedup is by `GL-JRNL-ID` and
SWIFT MUR respectively.

## Money & rounding

* All monetary fields: `PIC S9(13)V99 COMP-3`.
* All FX rates: `PIC S9(5)V9(8) COMP-3`, quoted units-per-USD.
* All percentages and tolerances: basis points (`PIC S9(5) COMP-3`).
* All dates: YYYYMMDD `PIC 9(08)`.
* Rounding: banker's rounding via `COMPUTE ... ROUNDED` on monetary
  destination fields; FXCONV always rounds.

## Error handling

File status `'00'`/`'02'` is success; `'10'` is end of file; `'23'` is
record not found.  Any other status causes the program to display a
diagnostic and continue with the next record (rejection-tolerant
processing).  Hard failures (open errors) abend the step with U4042.

## Future work

* Replace OFACCHK Soundex match with token-level fuzzy matching
  (Levenshtein, Jaro-Winkler).
* Add MT734 (refusal) and MT799 (free-format) generators.
* Move MT generation to the SWIFT gateway (currently inline).
