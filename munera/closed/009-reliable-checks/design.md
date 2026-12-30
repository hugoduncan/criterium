# Design

Correct each check where it is defined.

- Use `empty?` in the predicate. `transform` already states the condition with `have`. Do not compress in `transform`: that joins two operations and hides the error of the caller.
- Read the instrumentation state before the body and restore it in `finally`. Keep `with-preserved-instrumentation`, which starts its body with instrumentation on.
- Include the lower limit in the comparison. A wait cannot end early, so exactly 10000 ns is correct.
