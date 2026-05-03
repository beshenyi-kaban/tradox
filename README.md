# tradox

Batch trade-finance subsystem for documentary credits (letters of credit)
on z/OS with VSAM and DB2. Implements the issuing-bank side of the LC
lifecycle aligned with **UCP 600** and the **ISBP 821**, and emits
SWIFT category-7 messages (MT700, MT707, MT754, MT799).

## Scope

* Issuance of irrevocable documentary credits (sight, deferred, acceptance,
  negotiation).
* Amendments (increase/decrease, expiry extension, tolerance change,
  partial-shipment / transhipment toggles, beneficiary substitution).
* Document presentation: examination against credit terms, discrepancy
  capture (per ICC publication 680), waiver workflow.
* Drawings and settlement: sight payment, deferred maturity scheduling,
  acceptance creation, negotiation.
* Charges and fees: issuance commission, amendment fees, negotiation
  commission, commitment fee accrual (actual/360), reimbursement charges.
* General-ledger posting (double-entry, multi-currency, with FX
  revaluation).
* OFAC / SDN screening of applicant, beneficiary, advising / confirming
  bank, and 50K originator-information chains.
* Aging report, expiry projection, exposure by country / counterparty.
* SWIFT MT generation and parsing (subset).

## Architecture

```
                  +----------------+
   JCL  ─────────▶│   TRADOX driver │
                  +----------------+
                          │
        ┌────────┬────────┼────────┬────────┐
        ▼        ▼        ▼        ▼        ▼
     LCISSUE  LCAMEND  LCPRES   LCDRAW   FEEACC
        │        │        │        │        │
        │        │        ▼        │        │
        │        │     OFACCHK ◀───┘        │
        │        │        │                 │
        ▼        ▼        ▼                 ▼
     MT700GN  MT707GN  MT754PR           GLPOST
        \        \        /                 │
         \________\______/                  │
                  ▼                         ▼
            SWIFT outbound queue        GL journal
```

VSAM datasets:

| DD     | Org    | Key              | Purpose                  |
|--------|--------|------------------|--------------------------|
| LCMAST | KSDS   | LC-NUMBER (16)   | Credit master            |
| LCDRAW | KSDS   | LC-NUM + DRAW#   | Drawings / presentations |
| LCEVT  | ESDS   | RBA              | Event log (audit)        |
| OFAC   | KSDS   | SDN-NAME (35)    | Sanctions list snapshot  |
| CCY    | KSDS   | CCY (3)          | Currency reference rates |
| GLOUT  | QSAM   | seq              | GL posting feed          |
| MTOUT  | QSAM   | seq              | SWIFT outbound flat file |

## Build

```
JCL members:  JCL/COMPILE  JCL/LINK   JCL/DAILY
Compilers:    Enterprise COBOL 6.3 with DB2 coprocessor
Region:       0M, with LE(STORAGE=...,RPTSTG=ON) for tuning
```

## Daily cycle

`DAILY.jcl` runs in this order:

1. `OFACLOAD` — refresh SDN snapshot from Treasury delta file.
2. `FXLOAD`   — refresh CCY table from FX feed (mid-rates, EOD).
3. `LCAMEND`  — apply pending amendments (input flat file).
4. `LCPRES`   — examine queued presentations.
5. `LCDRAW`   — settle drawings reaching value date.
6. `FEEACC`   — accrue commitment fees, post quarterly fees on quarter-ends.
7. `AGING`    — produce LC aging and exposure report.
8. `MTSEND`   — release MT messages from MTOUT.

## Status / file-status conventions

All file I/O uses the `FILESTAT` copybook. A status of `'00'` is success;
`'02'` (duplicate alternate key) is treated as success; `'10'` is end of
file; `'23'` is record not found. Anything else aborts with U4042.

## Money representation

Monetary fields use `PIC S9(13)V99 COMP-3`. Quantities are in minor units
where the SWIFT message demands it (field 32B). The library never uses
floating point for money. FX rates use `PIC S9(5)V9(8) COMP-3` quoted as
"units of FROM per one unit of USD" (i.e. cross via USD).

## Discrepancy codes

See `docs/DISCREP.md` for the discrepancy catalogue (subset of ICC 680
codes, plus internal extensions in the 9xx range).

## Limitations

* Standby letters of credit (ISP98) are out of scope; use the SBLC subsystem.
* Transferable LCs: transferring-bank role only, no second-beneficiary
  re-transfer.
* No demand-guarantee (URDG 758) support.
