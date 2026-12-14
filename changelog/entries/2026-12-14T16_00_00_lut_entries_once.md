---
no-links: true
---

# FIXED
A recording of values with lookup tables (for example `SFixed` numbers in a
tuple, a `Vec` or a record) makes each lookup-table entry once. It made the
entries of all fields again for each new value of a signal, and kept them in
memory until the waveform was written. A composite value is new in nearly
every cycle, so memory and time grew with the cycles of the run: a test of a
design that records `SFixed` samples took 12 GB. Now the entries grow with
the different values of the fields, which their types bound.
