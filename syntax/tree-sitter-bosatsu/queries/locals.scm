[
  (source_file)
  (lambda)
  (case_clause)
  (if_clause)
  (elif_clause)
  (conditional_branch)
  (block)
  (tuple_block)
  (comprehension)
] @local.scope

; A standalone matches expression binds names only within its guard.
; For a branch condition, the enclosing clause includes its body too.
((matches_expression) @local.scope
  (#not-has-parent? @local.scope "if_clause" "elif_clause" "case_clause" "conditional_branch"))

((def_statement name: (_) @local.definition.function) @local.scope
  (#set! definition.function.scope "parent"))
(pattern [(identifier) (backticked_identifier)] @local.definition)
(named_pattern name: [(identifier) (backticked_identifier)] @local.definition)
(pattern (list [(identifier) (backticked_identifier)] @local.definition))
(pattern (list (splice [(identifier) (backticked_identifier)] @local.definition)))
(pattern (call (arguments [(identifier) (backticked_identifier)] @local.definition)))
(pattern (tuple [(identifier) (backticked_identifier)] @local.definition))
(pattern (tuple (annotated_expression [(identifier) (backticked_identifier)] @local.definition)))
(pattern (string (interpolation value: [(identifier) (backticked_identifier)] @local.definition)))

[(identifier) (backticked_identifier)] @local.reference
