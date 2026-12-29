# CRIT-viewer Viewer

Revision: 1

## Definition

A viewer supplies presentation methods for a selection of views and can supply
a final output when flushed. For example, `:print` writes text and `:none`
suppresses supported views.

## Boundary

The viewer determines how to present a requested view. The view plan
determines which views to request. A viewer need not support every possible
view.

## Identity rationale

The same report specification can target a terminal or a notebook without
changing the analysis.

## Kind labels

- contract

## Source locators

- `bases/criterium/src/criterium/view.clj`: `def-multi-view*`, `flush-viewer`
- `bases/criterium/src/criterium/viewer/print.clj`
- `bases/criterium/src/criterium/viewer/kindly.clj`
