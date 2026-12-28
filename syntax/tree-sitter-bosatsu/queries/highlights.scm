(comment) @comment

(package_declaration "package" @keyword)
(import_statement ["from" "import"] @keyword)
(import_item "as" @keyword)
(export_statement "export" @keyword)
(exposes_statement "exposes" @keyword)
(external_declaration ["external" "type"] @keyword)
(type_alias "type" @keyword)
(operator_name "operator" @keyword)
(quantified_type ["forall" "exists"] @keyword)
(named_pattern "as" @keyword)
(comprehension ["for" "in"] @keyword)
(match_expression "loop" @keyword)
(case_clause "case" @keyword)

["def" "struct" "enum" "if" "elif" "else" "match" "matches" "recur"] @keyword

(package_segment) @module
(type_identifier) @type
(constructor) @constructor
(boolean) @boolean
(wildcard) @variable.builtin
[(identifier) (backticked_identifier)] @variable
(type_variable (identifier) @type.parameter)

(def_statement name: [(identifier) (backticked_identifier)] @function)
(external_declaration "def" name: [(identifier) (backticked_identifier)] @function)
(call function: [(identifier) (backticked_identifier)] @function.call)
(method_call method: [(identifier) (backticked_identifier)] @function.method.call)
(parameter (pattern [(identifier) (backticked_identifier)] @variable.parameter))
(lambda parameters: (pattern [(identifier) (backticked_identifier)] @variable.parameter))
(lambda parameters: (pattern (tuple [(identifier) (backticked_identifier)] @variable.parameter)))
(lambda parameters: (pattern (tuple (annotated_expression [(identifier) (backticked_identifier)] @variable.parameter))))
(field name: [(identifier) (backticked_identifier)] @property)
(record_constructor (record (record_entry key: [(identifier) (backticked_identifier)] @property)))

(number) @number
(character) @string.special
; Only color the literal portions. Expressions inside each interpolation
; use the same captures as the code around the string.
["\"" "'" (string_content)] @string
(escape_sequence) @string.escape

(operator) @operator
["=" "->" "<-" "|" ".." "..."] @operator
(splice "*" @operator)
(kind) @type

["(" ")" "[" "]"] @punctuation.bracket
(record ["{" "}"] @punctuation.bracket)
[":" "," "." "/"] @punctuation.delimiter
(interpolation ["${" "$.{" "}"] @punctuation.special)
