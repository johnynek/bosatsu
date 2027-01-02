// Bosatsu chooses infix precedence from the spelling of each operator.
// Keep the chain in source order and leave that association to the compiler.
const PREC = { lambda: 1, ternary: 2, infix: 3, matches: 4, call: 5, union: 6, named: 7 };

const separated = (item, separator) => seq(item, repeat(seq(separator, item)));
const commas = item => seq(separated(item, ','), optional(','));

function delimited($, open, item, close, allowEmpty = true) {
  const padding = repeat(choice($._newline, $.comment));
  const items = seq(item, repeat(seq(',', padding, item)), optional(','), padding);
  return seq(open, padding, allowEmpty ? optional(items) : items, close);
}

function suite($, item, dedent) {
  return seq($._indent, separated(choice(item, $.comment), $._newline), dedent);
}

const decimal = /[0-9]+(_[0-9]+)*/;
const exponent = /[eE][+-]?[0-9]+(_[0-9]+)*/;

// StringUtil requires a Unicode scalar, excluding D800–DFFF and values
// above 10FFFF, in strings, character literals and quoted names alike.
const bmp = /([0-9a-cA-Ce-fE-F][0-9a-fA-F]|[dD][0-7])[0-9a-fA-F]{2}/;
const escape = seq('\\', choice(
  seq(choice('u', 'U0000'), bmp),
  /U00(0[1-9a-fA-F]|10)[0-9a-fA-F]{4}/,
  /x[0-9a-fA-F]{2}|o[0-7]{2}|[\\'"`$abfnrtv]/
));
const continued = /\\\r?\n/;

module.exports = grammar({
  name: 'bosatsu',

  externals: $ => [
    $._newline, $._eof, $._indent, $._dedent, $._enum_dedent, $._trailing_dot,
    $.comment, $._single_content, $._double_content,
  ],

  extras: _ => [/[ \t\f]+/, /\\[ \t]*\r?\n[ \t]*/],
  word: $ => $.identifier,

  // A comma, newline, or arrow can disambiguate a pattern from an
  // expression, or a contextual keyword from a name, well after its start.
  conflicts: $ => [
    [$.comprehension, $.record],
    [$._expression, $.record],
    [$.list, $.comprehension],
    [$.pattern, $.arguments],
    [$.pattern, $.list],
    [$.quantified_type, $._identifier],
    [$._unannotated, $.annotated_expression],
    [$.pattern, $._tuple_item],
    [$.tuple_block],
    [$.pattern, $._applied],
    [$.match_expression, $._identifier],
    [$.external_declaration, $._identifier],
    [$.export_statement, $._identifier],
  ],

  rules: {
    // The header follows Package.headerParser. An implicit package and
    // standalone expressions are useful in editor buffers and snippets.
    source_file: $ => {
      const end = choice($._newline, $._eof);
      const comments = repeat(seq($.comment, end));
      const header = item => seq(item, end, comments);
      return seq(
        optional($._newline), comments,
        optional(header($.package_declaration)),
        repeat(header($.import_statement)),
        optional(header($.export_statement)),
        repeat(header($.exposes_statement)),
        repeat(seq(choice(
          $.struct_declaration, $.enum_declaration, $.type_alias, $.external_declaration,
          $._declaration
        ), end, comments))
      );
    },

    _local_statement: $ => choice($.comment, $._declaration),
    _declaration: $ => choice($.def_statement, $.binding, $._expression),

    package_declaration: $ => seq(
      'package', field('name', $.package_name), optional($.comment)
    ),

    package_name: $ => separated($.package_segment, '/'),
    package_segment: _ => /[A-Z][A-Za-z0-9_]*/,

    import_statement: $ => seq(
      'from', field('module', $.package_name), 'import', token.immediate(/[ \t]+/),
      choice(commas($.import_item), delimited($, '(', $.import_item, ')', false)),
      optional($.comment)
    ),

    import_item: $ => choice(
      seq(field('name', $._name), optional(seq('as', field('alias', $._name)))),
      seq(field('name', $.type_identifier), optional(seq('as', field('alias', $.type_identifier))))
    ),

    export_statement: $ => seq(
      'export', choice(commas($.export_item), delimited($, '(', $.export_item, ')')),
      optional($.comment)
    ),

    export_item: $ => choice($._name, seq($.type_identifier, optional(seq('(', ')')))),

    exposes_statement: $ => seq(
      'exposes', choice(commas($.package_name), delimited($, '(', $.package_name, ')')),
      optional($.comment)
    ),

    // A block owns its statements. Its closing dedent leaves the following
    // newline available to the outer block, even for several nested suites.
    block: $ => seq($._indent, separated($._local_statement, $._newline), $._dedent),
    _body: $ => choice($.block, $._expression),

    def_statement: $ => seq(
      'def', $._signature, ':', field('body', $._body)
    ),

    _signature: $ => seq(
      field('name', $._name),
      optional($.type_parameters),
      repeat1(field('parameters', $.parameters)),
      optional(seq('->', field('return_type', $._type)))
    ),

    parameters: $ => delimited($, '(', $.parameter, ')'),
    parameter: $ => seq(field('pattern', $.pattern), optional($.type_annotation)),

    binding: $ => seq(
      field('pattern', $.pattern), optional($.type_annotation),
      choice('=', '<-'), field('value', $._body)
    ),

    external_declaration: $ => seq('external', choice(
      seq(choice('type', 'struct'), field('name', $.type_identifier), optional($.type_parameters)),
      seq('def', $._signature),
      seq(field('name', $._name), $.type_annotation)
    )),

    type_alias: $ => seq(
      'type', field('name', $.type_identifier), optional($.type_parameters),
      '=', field('value', $._type)
    ),

    struct_declaration: $ => seq(
      'struct', field('name', $.type_identifier), optional($.type_parameters),
      optional(field('fields', $.fields))
    ),

    enum_declaration: $ => seq(
      'enum', field('name', $.type_identifier), optional($.type_parameters), ':',
      field('body', choice($.variants, $.enum_block))
    ),

    enum_block: $ => suite($, $.variants, $._enum_dedent),
    variants: $ => seq(commas($.variant), optional($.comment)),
    variant: $ => seq(
      field('name', $.constructor), optional($.type_parameters), optional($.fields)
    ),

    fields: $ => delimited($, '(', $.field, ')'),
    field: $ => seq(
      field('name', $._name), optional($.type_annotation),
      optional(seq('=', field('default', $._expression)))
    ),

    type_annotation: $ => seq(':', field('type', $._type)),
    type_parameters: $ => delimited($, '[', $.type_parameter, ']'),
    type_parameter: $ => seq($.type_variable, optional(seq(':', $.kind))),
    kind: $ => prec.right(seq(
      optional(choice('+', '-', '👻')), choice('*', seq('(', $.kind, ')')),
      optional(seq('->', $.kind))
    )),

    _type: $ => choice(
      $.type_identifier, $.type_variable, $.type_tuple, $.type_application,
      $.function_type, $.quantified_type
    ),
    type_tuple: $ => delimited($, '(', $._type, ')'),
    type_application: $ => prec.left(2, seq($._type, delimited($, '[', $._type, ']'))),
    function_type: $ => prec.right(1, seq($._type, '->', $._type)),
    quantified_type: $ => prec.right(seq(
      choice('forall', 'exists'), separated($.type_parameter, ','), '.', $._type
    )),

    // Patterns and expressions share their literal and constructor syntax.
    pattern: $ => choice(
      $._primary, $.call, $.named_pattern, $.union_pattern
    ),
    named_pattern: $ => prec.left(PREC.named, seq($.pattern, 'as', field('name', $._name))),
    // In `x matches A | B` the bar belongs to the pattern. A newline
    // normally ends the expression, so only prefer a union at a visible bar.
    union_pattern: $ => choice(
      prec.left(PREC.union, seq($.pattern, '|', optional($._newline), $.pattern)),
      prec.left(1, seq(
        $.pattern, $._newline, repeat(seq($.comment, $._newline)),
        '|', optional($._newline), $.pattern
      ))
    ),

    _expression: $ => choice($._unannotated, $.annotated_expression),
    _unannotated: $ => choice(
      $._applied, $.infix_expression, $.matches_expression,
      $.lambda, $.conditional, $.if_expression, $.match_expression
    ),

    // Declaration.parser applies a type annotation after calls and before
    // matches and infix operators. A branch's colon can end its condition.
    _applied: $ => choice($._primary, $.call, $.method_call),
    annotated_expression: $ => seq($._applied, $.type_annotation),

    _primary: $ => choice(
      $._name, $.constructor, $.wildcard, $.boolean, $.string, $.character, $.number,
      $.tuple, $.list, $.record, $.record_constructor
    ),

    // In `x matches Some(y)`, the argument list belongs to Some. Calling
    // the result of matches would require parentheses around that expression.
    call: $ => prec.left(PREC.call, seq(
      field('function', $._applied), field('arguments', $.arguments)
    )),

    method_call: $ => prec.left(PREC.call, seq(
      field('receiver', $._applied), '.', field('method', choice($._name, $.tuple)),
      field('arguments', $.arguments)
    )),

    // The opening parenthesis must touch the function name. This also
    // distinguishes the export header from a call to a function named export.
    arguments: $ => delimited($, token.immediate('('), choice(
      $._expression, $.named_pattern, '...'
    ), ')'),

    infix_expression: $ => prec.left(PREC.infix, seq(
      $._expression, choice($.operator, '|'), optional($._newline), $._expression
    )),

    _matches: $ => prec.right(PREC.matches, seq(
      $._expression, 'matches', field('pattern', $.pattern)
    )),
    _guarded_matches: $ => prec.right(PREC.ternary, seq(
      $._matches, 'if', field('guard', $._expression)
    )),
    // Shift `if` into a guard, but leave `else` for the enclosing ternary
    // in `a if x matches Some(y) if p(y) else b`.
    matches_expression: $ => choice(
      prec.right(PREC.ternary, $._matches),
      prec(PREC.matches, $._guarded_matches)
    ),

    lambda: $ => prec.right(PREC.lambda, seq(
      field('parameters', $.pattern), '->', field('body', $._body)
    )),

    conditional: $ => prec.right(PREC.ternary, seq(
      $.conditional_branch, 'else', $._expression
    )),
    // A name bound in the condition is in scope in the true branch only.
    conditional_branch: $ => prec.right(PREC.ternary, choice(
      seq($._expression, 'if', field('condition', $._expression)),
      // Only a guarded match can supply the implicit true branch.
      field('condition', alias($._guarded_matches, $.matches_expression))
    )),

    if_expression: $ => {
      const between = seq($._newline, repeat(seq($.comment, $._newline)));
      return seq($.if_clause, repeat(seq(between, $.elif_clause)), between, $.else_clause);
    },
    if_clause: $ => seq('if', field('condition', $._expression), ':', field('body', $._body)),
    elif_clause: $ => seq('elif', field('condition', $._expression), ':', field('body', $._body)),
    else_clause: $ => seq('else', ':', field('body', $._body)),

    match_expression: $ => seq(
      choice('match', 'recur', 'loop'), field('subject', $._expression), ':',
      field('body', choice($.case_clause, $.match_block))
    ),
    match_block: $ => suite($, choice($.case_clause, $.if_clause, $.else_clause), $._dedent),
    case_clause: $ => seq(
      'case', field('pattern', $.pattern), optional(seq('if', field('guard', $._expression))),
      ':', field('body', $._body)
    ),

    // Parentheses can also group a sequence of local declarations.
    tuple: $ => delimited($, '(', $._tuple_item, ')'),
    _tuple_item: $ => choice($._expression, $.tuple_block, $.named_pattern),
    tuple_block: $ => seq(
      choice($.binding, $.def_statement), $._newline,
      separated($._local_statement, $._newline)
    ),

    list: $ => delimited($, '[', choice(
      $._expression, $.splice, $.named_pattern, $.comprehension
    ), ']'),
    splice: $ => seq('*', $._expression),
    comprehension: $ => seq(
      choice($._expression, $.splice, $.record_entry),
      optional($._newline), 'for', field('pattern', $.pattern),
      'in', field('source', $._expression),
      optional(seq('if', field('condition', $._expression)))
    ),

    // Braces hold the entries of a dictionary or a record, or the items of
    // a set. An item has no type annotation of its own, because its colon
    // would start the value of an entry. Declaration.parser also rejects a
    // literal that mixes entries with items.
    record_constructor: $ => seq($.constructor, $.record),
    record: $ => delimited($, '{', choice(
      $.record_entry, $.spread, $.comprehension, $._unannotated, '...'
    ), '}'),
    record_entry: $ => seq(field('key', $._expression), ':', field('value', $._expression)),
    spread: $ => seq('..', $._expression),

    // A contextual word only becomes a keyword in the corresponding production.
    _name: $ => choice($._identifier, $.backticked_identifier, $.operator_name),
    _identifier: $ => choice(
      $.identifier,
      ...[
        'loop', 'case', 'type', 'external', 'export', 'from', 'exposes',
        'package', 'as', 'for', 'in', 'forall', 'exists'
      ].map(word => alias(word, $.identifier)),
      // An operator followed by a newline is a complete name in its own
      // right, even if the next line could be the RHS of an infix expression.
      prec(-1, alias('operator', $.identifier))
    ),
    identifier: _ => /[a-z][A-Za-z0-9_]*/,
    type_variable: $ => $._identifier,
    type_identifier: _ => /[A-Z][A-Za-z0-9_]*/,
    constructor: _ => /[A-Z][A-Za-z0-9_]*/,
    boolean: _ => choice('True', 'False'),
    wildcard: _ => '_',
    backticked_identifier: _ => token(seq(
      '`', repeat(choice(/[^`\\]+/, escape, continued)), '`'
    )),
    operator_name: $ => seq('operator', choice($.operator, '|')),
    operator: _ => {
      // Operators.operatorToken reserves =, ., -> and <- on their own.
      // Longer operators can contain any of those sequences.
      const ordinary = /[!$%&*+\/?^|~]/;
      const other = choice(ordinary, '=', '.');
      const symbol = choice(other, '-', '<', '>');
      return token(choice(
        ordinary, '-', '<', '>',
        seq(choice(other, '>'), symbol),
        seq('-', choice(other, '-', '<')),
        seq('<', choice(other, '<', '>')),
        seq(symbol, symbol, repeat1(symbol))
      ));
    },

    number: $ => choice(
      token(seq(optional(/[+-]/), choice(
        /0([xX](_?[0-9A-Fa-f])+|[oO](_?[0-7])+|[bB](_?[01])+)(i64)?/,
        seq(decimal, 'i64')
      ))),
      seq(token(seq(optional(/[+-]/), decimal)), optional($._trailing_dot)),
      token(seq(optional(/[+-]/), choice(
        '∞', seq(decimal, exponent),
        seq(optional(decimal), '.', decimal, optional(exponent)),
        seq(decimal, '.', exponent)
      ))),
      '.NaN'
    ),

    string: $ => choice(
      seq('"', repeat(choice(
        alias($._double_content, $.string_content),
        $._string_part
      )), token.immediate('"')),
      seq("'", repeat(choice(
        alias($._single_content, $.string_content),
        $._string_part
      )), token.immediate("'"))
    ),
    _string_part: $ => choice(
      alias(token.immediate('$'), $.string_content), $.escape_sequence, $.interpolation
    ),
    escape_sequence: _ => token.immediate(choice(escape, continued)),
    interpolation: $ => seq(
      choice(token.immediate('${'), token.immediate('$.{')),
      field('value', $._expression), '}'
    ),

    character: _ => token(choice(
      seq(".'", choice(/[^'\\]/, escape), "'"),
      seq('."', choice(/[^"\\]/, escape), '"')
    )),
  },
});
