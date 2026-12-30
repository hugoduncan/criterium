❌ A replay test that only compares two runs with the same seed can pass when the result contains nothing random.

In task 006, the replay test for `modes` used the values 1 to 100. This uniform data has no mode, so there were no confidence intervals to repeat. The result map was not empty, so a `seq` check on the metric also passed.

✅ Verified: with that data, `modes` gives equal results for seeds 42 and 43. With `(tu/gaussian-samples 100 50.0 10.0 42)` it finds one mode, and the results differ.

🔁 For a test of a seeded analysis:

- Assert that the random part exists, for example `(seq (get-in a [:modes :modes path :modes]))`. A check of the outer map is not sufficient.
- Assert equal results for the same seed, and different results for a different seed.
- Do this for each analysis. In the same plan, KDE and distribution fits changed with the seed, but `modes` did not.

See `seeded-plan-test` in `criterium.analyse.provenance-test`. The same principle for JIT tests is in `jit-behavioural-test-teeth.md`.
