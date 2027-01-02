# R installation and KDE of a LongArray

The user asked for the correction of two known defects that the [state notes](../../../mementum/state.md) recorded.

- **R packages.** In `tests.yml`, `install.packages` gives only a warning when a package does not build. The step passes, and the fault shows later as a test error. A developer who reads a failed CI run must then search for the cause.
- **KDE.** `criterium.stats.kde/kde` states that it accepts a `LongArray`, but throws `ClassCastException`.

## Limits

No other change of behaviour. Record other faults in the state notes, and do not correct them. This includes the other functions that state that they accept a `LongArray` and throw.
