# @abaplint/runtime

Runtime
## Long-lived hosts

`new ABAP()` sets `sy-datum`, `sy-uzeit`, `sy-datlo` and `sy-timlo` once, afterwards only `GET TIME` changes them. A host that keeps one instance for many requests, eg. a server or a browser page, calls `abap.beginDialogStep()` at the start of each request, like a system sets these fields at the start of each dialog step.
