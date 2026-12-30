# Validation

Production code must not depend on Spec or Malli for validation.

Development and test instrumentation may use these libraries to check existing
contracts. The choice of validation library must not determine production
data representations or behaviour.
