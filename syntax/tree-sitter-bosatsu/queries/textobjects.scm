(def_statement body: (_) @function.inner) @function.outer
(lambda body: (_) @function.inner) @function.outer
(parameter pattern: (_) @parameter.inner) @parameter.outer
(call arguments: (arguments) @call.inner) @call.outer
(method_call arguments: (arguments) @call.inner) @call.outer
(case_clause body: (_) @conditional.inner) @conditional.outer
(if_clause body: (_) @conditional.inner) @conditional.outer
(elif_clause body: (_) @conditional.inner) @conditional.outer
(else_clause body: (_) @conditional.inner) @conditional.outer
(comment) @comment.outer
