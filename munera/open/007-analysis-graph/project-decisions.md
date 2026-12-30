# Project decisions

## Tests can require Graphviz

The test of the [analysis graph](design.md#dot-text) runs `dot` on the exported text. It fails when `dot` is not on the path. It does not skip. A skipped check gives no evidence that Graphviz accepts the text.

Developers and the CI test jobs must install Graphviz. Production code does not use it.

Alternative: skip the test when `dot` is absent. This needs no installation, but CI then checks nothing.
