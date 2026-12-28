(def_statement name: (_) @name) @definition.function
(external_declaration "def" name: (_) @name) @definition.function
(struct_declaration name: (type_identifier) @name) @definition.class
(enum_declaration name: (type_identifier) @name) @definition.class
(type_alias name: (type_identifier) @name) @definition.type
(variant name: (constructor) @name) @definition.constant
(call function: [(identifier) (backticked_identifier)] @name) @reference.call
(method_call method: [(identifier) (backticked_identifier)] @name) @reference.call
