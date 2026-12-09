# 256t.org

## Ecosystem principles

This repository is part of the 256t ecosystem and follows
[PRINCIPLES.md](https://github.com/curtcox/Tools-for-pages-with-state-in-URL-fragments/blob/main/PRINCIPLES.md).
Where these instructions and the principles disagree, the principles win unless a deviation below
says otherwise. Do not add an undeclared deviation: if a task needs one, ask the owner, and record
it here once approved (PRINCIPLES.md §13).

### Deviations

From the first audit against the default branch on 2026-12-09. Each entry is backed by evidence in
this repository; rules not yet checked are listed separately. Remove an entry when it is fixed.

- **§8.3.3, §10.5** "Remember connection" stores the desktop helper's connection URL, which
  browser-support/README.md documents as a bearer capability, in 256t.org's localStorage
  (`browser-support/web/connection-preference.mjs`). Plan: owner to decide whether to keep it
  session-only or keep this as a permanent deviation.

Not yet audited: §3.3.1 (negative vectors in cids/ for independent implementations), §3.3.3,
§6.2 (cache-write verification in the helper and extensions), §8.3.2 (no version marker on the
spec or the Worker), §12.2.
