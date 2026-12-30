❌ A test in the Kaocha suite can run without Malli instrumentation, although `tests.edn` enables it.

The hook calls `instrument!` one time, before the run. `with-clean-instrumentation` in `criterium.schema.instrument-test` always leaves instrumentation off. Kaocha randomizes the order, so any test that runs later gets no validation. A schema fault then stays hidden, or a test that expects a validation error fails only for some seeds.

✅ Verified (task 008): `instrumented?` for `helpers/stats` was true before `unstrument!-test` and false after it.

🔁 For a test that depends on validation:

- Use `with-preserved-instrumentation` from the same namespace. It enables instrumentation if necessary and restores the previous state.
- Assert `(inst/instrumented? #'the-var)` for each var that must validate. Without this, a test that accepts valid data can pass with no validation.
- Include an invalid input, and check for `:malli.core/invalid-input`, not for any exception.
- For acceptance evidence, run the test alone in a new Kaocha process with `--focus`.
