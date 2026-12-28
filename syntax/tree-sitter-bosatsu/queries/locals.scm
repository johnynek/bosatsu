[
  (source_file)
  (lambda)
  (case_clause)
  (block)
  (tuple_block)
  (comprehension)
] @local.scope

((def_statement name: (_) @local.definition.function) @local.scope
  (#set! definition.function.scope "parent"))
(pattern [(identifier) (backticked_identifier)] @local.definition)
(named_pattern name: [(identifier) (backticked_identifier)] @local.definition)
(pattern (list (identifier) @local.definition))
(pattern (list (splice (identifier) @local.definition)))
(pattern (call (arguments (identifier) @local.definition)))
(pattern (tuple (identifier) @local.definition))
(pattern (string (interpolation value: (identifier) @local.definition)))

[(identifier) (backticked_identifier)] @local.reference
