# Project decisions

## Tests can require Graphviz

The test of the [analysis graph](design.md#dot-text) runs `dot` on the exported text. It also renders special characters and checks that the nodes, edges and labels keep their meaning. The test fails when `dot` is not on the path, and the failure names Graphviz. It does not skip. A skipped check gives no evidence that Graphviz accepts the text.

Developers and CI must install Graphviz. The test jobs of `.github/workflows/tests.yml` and `.github/workflows/release.yml` both run this test, so both must install it. If only the first does, a release can stop at its tests. `.claude/CLAUDE.md` names the tools that developers need, and must name Graphviz. Production code does not use it.

Alternative: skip the test when `dot` is absent. This needs no installation, but CI then checks nothing.
