# Discrepancy code catalogue

Internal subset of ICC publication 680 codes used by `LCPRES`.
Discrepancy codes are 4 chars, alphanumeric, upper-case.

| Code | Description                                  |
|------|----------------------------------------------|
| D101 | Presentation after expiry                    |
| D201 | Late shipment                                |
| D301 | Stale documents (> 21 days after shipment)   |
| D302 | Stale documents per credit-specified period  |
| D401 | Currency mismatch                            |
| D501 | Amount exceeds LC headroom                   |
| D502 | Short-shipment below tolerance               |
| D601 | Partial shipment effected (not allowed)      |
| D701 | Goods description differs from credit        |
| D702 | Marks and numbers differ                     |
| D801 | Inconsistent data among documents (ISBP A23) |
| T501 | Credit expired                               |
| T502 | Credit cancelled                             |

Internal extension range (9xx) for issuer-specific operational checks
(e.g. dual-control breach, sanctions-derived freeze) must not appear in
external advice messages (MT734 / MT799).
