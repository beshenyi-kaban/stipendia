# stipendia

Batch processing subsystem for federal retirement & disability benefit
payments (Title II OASDI / Title XVI SSI). Runs the monthly entitlement
cycle: PIA recomputation, COLA application, Medicare Part B / IRMAA
premium deduction, voluntary federal withholding (W-4V), payment
generation (Treasury check + NACHA PPD direct deposit), reclamation
and return processing (Green Book / R-codes), GL hand-off, and annual
SSA-1099 production.

## Components

| Module     | Purpose                                                 |
|------------|---------------------------------------------------------|
| STIPDRIV   | Cycle orchestrator; checkpoint/restart                  |
| STIP010    | Entitlement: AIME, PIA bend points, ARF/DRC, WEP/GPO    |
| STIP020    | Annual COLA application (CPI-W, 3rd quarter)            |
| STIP030    | SMI / IRMAA deduction, voluntary federal withholding    |
| STIP040    | Payment generation: NACHA PPD + Treasury check print    |
| STIP050    | Reclamation & ACH return (R-codes) processing           |
| STIP060    | GL posting (general ledger interface)                   |
| STIP070    | Annual SSA-1099 / 1099-R box population                 |

## File layout

    src/        COBOL programs (IBM Enterprise COBOL, free-format)
    copybook/   Record layouts (BENMAST, PAYMENT, AUDIT, GLACCT)
    jcl/        Production JCL procs
    test/       Sample inputs and expected register output

## Cycle

The monthly cycle is initiated by STIPMAIN.JCL on the second-to-last
business day of each month. Payments dated the third of the following
month (or the prior business day when the third falls on a weekend
or federal holiday).

## Build

Compile with Enterprise COBOL 6.4 or later, using QUOTE, ARITH(EXTEND),
TRUNC(OPT), NSYMBOL(NATIONAL). The PROCs assume DFSORT for SORT steps
and DB2 only for the GL posting step (STIP060).

## Compliance

Designed for SSA POMS GN 02402 (payment), GN 02201 (overpayment / due
process), and Treasury Green Book Chapter 5 (ACH reclamation). The
SSA-1099 step follows IRS Publication 915 box conventions.
