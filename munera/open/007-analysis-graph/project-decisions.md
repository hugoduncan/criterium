# Project decisions

## The Graphviz test has its own suite

The user made this decision. It replaces an earlier choice of the design, to run the test in `:all`.

The test of the [analysis graph](design.md#dot-text) runs `dot` on the exported text and checks that the nodes, edges and labels keep their meaning. It is in the `:graphviz` suite of `validation-tests.edn`, next to the `:validation` suite that needs R. `clojure -M:validation :graphviz` runs it alone, without R.

The test fails when `dot` is not on the path, and the failure names Graphviz. It does not skip, because a skipped check gives no evidence.

The "Validation tests" step of `.github/workflows/tests.yml` runs all suites of that file, thus this workflow installs Graphviz before that step. The `:all` suite and `.github/workflows/release.yml` do not need Graphviz. Consequence: the release workflow does not do this check, as it does not do the R checks. Production code does not use Graphviz.

Alternatives:

- Run the test in `:all`. Each developer and both workflows must then install Graphviz.
- Skip the test when `dot` is absent. CI can then pass and check nothing.
