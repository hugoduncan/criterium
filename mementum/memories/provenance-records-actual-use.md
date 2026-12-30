❌ A provenance record can be plausible but wrong: it says what the step was given, not what the calculation used.

`provenance/assoc-result` removes only absent inputs. It cannot know that a present input or option had no effect. In task 006, two self-reviews and the implementation review each found such faults:

- A digest histogram listed outliers, and a Knuth histogram listed quantiles. Neither uses them.
- Tail analysis recorded a threshold quantile that an explicit `:threshold` overrides.
- The bootstrap record omitted the quantiles that the code always adds.
- Domain records omitted fallback sources and box-plot sources.

🔁 When you add or change an analysis:

- Follow each branch (raw or digest, method, override, fallback) to the calculation. Record only the inputs and options that this branch reads.
- Resolve each default one time. Give the same value to the calculation and to the record.
- Test each branch with all optional inputs present. If an unused input is absent from the fixture, the fault stays hidden.
- Compare the full `:inputs` and `:options` maps, not one key. For a recorded path, check that its value is the reported value.

See `histogram-test` and `domain-fallbacks-test` in `criterium.analyse.provenance-test`.
