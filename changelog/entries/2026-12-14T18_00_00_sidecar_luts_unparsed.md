---
no-links: true
---

# FIXED
Writing a waveform's sidecar no longer decodes its lookup-table entries, and
a passing test reads only the start of the sidecar that an earlier failure
left. Types with lookup tables, such as `SFixed` numbers, have an entry for
each value they take, and decoded entries took up to eight times the size of
the sidecar in memory.
