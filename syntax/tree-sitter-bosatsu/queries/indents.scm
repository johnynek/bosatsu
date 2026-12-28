[
  (def_statement)
  (enum_declaration)
  (match_expression)
  (case_clause)
  (if_clause)
  (if_expression)
  (elif_clause)
  (else_clause)
  (lambda)
  (parameters)
  (arguments)
  (fields)
  (tuple)
  (list)
  (record)
] @indent.begin
(binding value: (block)) @indent.begin
["elif" "else" ")" "]" "}"] @indent.branch
[")" "]" "}"] @indent.end
