❌ The `digest-samples` test helper does not have the shape of real sampled-function data.

The helper in `criterium.analyse.digest-samples-test` adds `:batch-size`, `:num-samples` and `:eval-count`. `sampler/samples-map` of a sampled function has none of these keys, and its `:source-id` is nil. Thus the tests with the helper passed while the schema for `:criterium/stats` required a batch size, which rejects real unbatched data under instrumentation (task 008).

🔁 For a change to digest analysis, schemas or viewers:

- Include one test that starts from a real sampled function: call it, then use `sampler/samples-map`. See `sampled-calls` in `criterium.schema.instrument-test`.
- Get the original population from the digest weight (`t-digest/sample-count`), not from metadata.
- Do not add metadata to the data to satisfy a schema. Require a batch size only where the raw source is known (`metric->values`). `:criterium/stats` does not tell you which source supplied it.
