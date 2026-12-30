❌ A test can run without Malli instrumentation, although `tests.edn` enables it.

The Kaocha hook calls `instrument!` one time, before the run. The state is global, and Kaocha randomizes the order. If one test leaves instrumentation off, all tests that run later get no validation. A schema fault then stays hidden, or a test that expects a validation error fails only for some seeds. A run without the hooks, such as `clojure.test/run-tests` in a REPL, has no instrumentation at all.

✅ This occurred: `with-clean-instrumentation` in `criterium.schema.instrument-test` always left instrumentation off. Task 009 corrected it (`d4e41beb`), and `with-clean-instrumentation-test` protects it.

🔁 For a test that changes the state: do not call `unstrument!` directly. Use `with-clean-instrumentation` (body starts with it off) or `with-preserved-instrumentation` (body starts with it on). Both restore the previous state.

🔁 For a test that depends on validation:

- Assert `(inst/instrumented? #'the-var)` for each var that must validate. Without this, a test that accepts valid data can pass with no validation.
- Include an invalid input, and check for `:malli.core/invalid-input`, not for any exception.
- For acceptance evidence, run the test alone in a new Kaocha process with `--focus`.
