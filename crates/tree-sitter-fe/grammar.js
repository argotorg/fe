/// <reference types="tree-sitter-cli/dsl" />

// Operator precedence levels (from Fe compiler's binding powers)
const PREC = {
  ASSIGN: 1,        // = and augmented assignment (bp 11,10)
  RANGE: 2,         // .. (bp 40,41)
  OR: 3,            // || (bp 50,51)
  AND: 4,           // && (bp 60,61)
  COMPARE: 5,       // == != < > <= >= (bp 70,71)
  BITOR: 6,         // | (bp 80,81)
  BITXOR: 7,        // ^ (bp 90,91)
  BITAND: 8,        // & (bp 100,101)
  SHIFT: 9,         // << >> (bp 110,111)
  ADD: 10,          // + - (bp 120,121)
  MUL: 11,          // * / % (bp 130,131)
  EXP: 12,          // ** right-assoc (bp 141,140)
  UNARY: 13,        // ! - ~ + (bp 145)
  CAST: 14,         // as (bp 146)
  POSTFIX: 15,      // call, index, field (bp 147-151)
  PATH: 16,
};

module.exports = grammar({
  name: 'fe',

  extras: $ => [
    /\s/,
    $.line_comment,
    $.block_comment,
  ],

  externals: $ => [
    $._automatic_semicolon,
    $._block_comment_content,
    $._block_comment_end,
    $._generic_open,
    $._comparison_lt,
    $._quote_keyword,
    $._quote_enter,
    $._quote_leave,
    $._quote_splice_start,
    $._quote_signature_end,
    // Zero-width marker before the `{` of a record expression, emitted only
    // when the brace is on the same line as what precedes it.
    $._record_brace,
    // Zero-width: the `{` follows its path after a line break or a comment,
    // which the compiler's parser does not read as a record initializer. A record
    // expression allows only `}` after it, so the `{` is an error there.
    $._record_brace_misplaced,
    $._kind_generic_start,
    $._kind_name,
    $._kind_arrow_name,
    $._kind_open,
    $._kind_close,
    $._kind_star,
    $._carry_keyword,
    $._default_bound_identifier,
    $._inner_attribute_end,
  ],

  word: $ => $.identifier,
  inline: $ => [$._contextual_identifier, $._non_mode_type],

  supertypes: $ => [
    $._type,
    $._pattern,
    $._item,
    $._statement,
  ],

  conflicts: $ => [
    [$.tuple_type, $.tuple_expression, $.tuple_pattern],
    [$.path_type, $._condition_operand, $._condition_atom_no_let, $._path],
    [$._type, $._expression, $._quoted_name, $._pattern],
    [$.path_type, $._expression, $._pattern_path],
    [$.path_type, $._expression, $._pattern_path, $._path],
    [$.path_type, $._condition_operand, $._path],
    [$._expression, $._pattern_path],
    [$._expression, $._pattern_path, $._path],
    [$._type, $._quoted_name, $._pattern],
    // Keep tuple and constructor patterns viable until a following ::
    // distinguishes a computed receiver from a completed pattern.
    [$.tuple_type, $.tuple_pattern],
    [$.path_type, $._pattern_path],
    [$.path_type, $._pattern_path, $._path],
    [$._type, $._pattern_path],
    [$._pattern_path, $._path],
    [$.path_type, $._expression, $._condition_atom_no_let, $._path],
    [$.path_type, $._expression],
    [$.path_type, $._expression, $._path],
    [$.path_type, $._path],
    [$.call_type],
    [$._type, $.call_type],
    [$._type, $._expression],
    [$._expression, $._condition_atom_no_let, $._path],
    [$._expression, $._condition_atom_no_let, $._path, $.path_segment],
    [$.uses_param, $._type, $._quoted_name],
    [$._condition_operand, $._condition_atom_no_let, $._quoted_name, $._quote_splice],
    [$._condition_operand, $._condition_atom_no_let, $._quoted_name],
    [$._type, $._expression, $._quoted_name],
    [$.recv_arm_pattern, $._quoted_name],
    [$.fn_shape, $._quoted_name],
    [$.uses_param, $._quoted_name],
    [$._expression, $._quoted_name, $._pattern],
    [$._expression, $._quoted_name, $.identifier_pattern],
    [$._quoted_name, $._attribute_body],
    [$._condition_operand, $._quoted_name],
    [$._quoted_name, $._pattern],
    [$._type, $._quoted_name],
    [$._expression, $._quoted_name],
    [$._condition_operand, $._condition_atom_no_let, $._quote_splice],
    [$._match_arm_splice, $._terminated_quote_splice],
    [$._condition_atom_no_let, $._quote_splice],
    [$._expression, $._quote_splice, $.quote_splice_statement],
    [$._quote_splice, $.quote_spread_statement],
    [$._mutable_uses_type, $.mode_type],
    [$._uses_list_element, $.tuple_type],
    [$.uses_param, $._type],
    [$.record_expression, $._pattern_path],
    [$.tuple_expression, $.tuple_pattern],
    [$.trait_type_item, $.type_alias],
    [$.literal_pattern, $.literal],
    [$.where_clause],
    // `pub (` in a tuple struct field is either a visibility restriction such
    // as `pub(ingot)` or a plain `pub` followed by a tuple type.
    [$.visibility],
    [$.qualified_path_type, $.qualified_path_expression],
    [$.tuple_type, $.tuple_expression],
    // A quotation body that is a block, a list of members or a list of items
    // reads alike until a splice, a shape member or the end settles it.
    [$.quote_members, $.quote_items, $._quote_block],
    [$.quote_items, $._quote_block],
    // Self type vs self path segment vs expression
    [$.self_type, $.path_segment],
    [$.self_type, $._path, $.path_segment],
    [$.self_type, $._expression, $.path_segment],
    // `Fn(..)` callable shape vs a path in a where-clause bound
    [$.fn_shape, $.path_segment],
    [$.fn_shape, $._path, $.path_segment],
    // `Step<ref> = ..` vs a generic type argument `Step<T>`, until the `=`
    [$.assoc_type_generic_arg, $._path, $.path_segment],
    // recv arm pattern
    [$.recv_arm_pattern],
    // scoped_path / path ambiguity: identifiers, scoped_path, keywords can be
    // expression, _path (for further ::), or path_segment (for type paths)
    [$._expression, $.path_segment],
    [$._path, $.path_segment],
    // When seeing `ident <`, could be expression (instantiation), _path (scoped_path
    // with generic args), or path_segment. Need three-way conflict.
    [$._expression, $._path, $.path_segment],
    [$._expression, $._path],
    [$._condition_atom, $._condition_no_or_no_let],
    // attribute name can be identifier or path (path starts with path_segment which is identifier)
    // recv arm pattern name can be identifier or path
    // an attribute argument can be a key or an expression
    [$.attribute_arg, $._expression],
    // an attribute list after a contract field can start another field, the
    // `init` block or a `recv` block
    [$.contract_fields],
    [$._condition_operand, $._condition_atom_no_let, $._path],
    [$._condition_operand, $._condition_atom_no_let, $._path, $.path_segment],
    [$._condition_operand, $._condition_atom_no_let],
    [$._condition_operand, $._path, $.path_segment],
    [$._condition_operand, $._path],
  ],

  rules: {
    // A statement at the top level is read as one only when nothing else
    // reads its tokens, so a block after a function reads as the function's
    // body or a braced `where` condition first.
    source_file: $ => seq(
      optional($.inner_attribute_list),
      repeat(choice($._item, prec.dynamic(-1, $._statement))),
    ),

    // Statement terminator: either an explicit ';' or an automatic one
    // inserted by the external scanner at newline boundaries.
    // This mirrors tree-sitter-javascript's _semicolon approach.
    _terminator: $ => choice(';', $._automatic_semicolon),

    // ==================== ITEMS ====================

    _item: $ => choice(
      $.use_statement,
      $.const_definition,
      $.function_definition,
      $.struct_definition,
      $.enum_definition,
      $.contract_definition,
      $.msg_definition,
      $.trait_definition,
      $.impl_block,
      $.impl_trait,
      $.type_alias,
      $.mod_definition,
      $.extern_block,
    ),

    // Use statement: use path::to::{A, B}
    use_statement: $ => seq(
      optional($.attribute_list),
      optional($.visibility),
      'use',
      $.use_tree,
    ),

    // use_tree handles the entire use path + suffix as one unit
    // to avoid ambiguity at :: boundaries.
    // Possible forms:
    //   Foo::Bar            (simple import)
    //   Foo::Bar as Baz     (renamed import)
    //   Foo::Bar::{A, B}    (grouped imports)
    //   Foo::Bar::*         (glob import)
    //   {A, B}              (bare group)
    //   *                   (bare glob)
    use_tree: $ => prec.right(seq(
      repeat(seq($.use_path_segment, '::')),
      choice(
        seq($.use_path_segment, optional(seq('as', choice($._quoted_name, '_')))),
        $.use_tree_list,
        '*',
      ),
    )),

    use_tree_list: $ => seq(
      '{',
      sepTrailing($.use_tree, ','),
      '}',
    ),

    use_path_segment: $ => choice(
      $._quoted_name,
      'self',
      'super',
      'ingot',
    ),

    // Const definition: const NAME: Type = expr
    const_definition: $ => seq(
      optional($.attribute_list),
      optional($.visibility),
      'const',
      field('name', $._quoted_name),
      ':',
      field('type', $._type),
      optional($.uses_clause),
      '=',
      field('value', $._expression),
      $._terminator,
    ),

    // Function definition: fn name<T>(params) -> Type uses (...) where ... { body }
    function_definition: $ => prec.right(seq(
      $._function_signature,
      // A block that could be the body or a braced `where` condition after a
      // `,` is the body, as the compiler's parser reads it.
      field('body', prec.dynamic(1, $.block)),
    )),

    _member_function: $ => prec.right(seq(
      $._function_signature,
      optional(field('body', prec.dynamic(1, $.block))),
    )),

    // A `uses` right after a signature is its clause, not a trait row item.
    _function_signature: $ => prec.right(seq(
      optional($.attribute_list),
      optional($.visibility),
      optional('unsafe'),
      optional('const'),
      'fn',
      field('name', $._quoted_name),
      optional($.generic_param_list),
      $.parameter_list,
      optional(seq('->', field('return_type', $._type))),
      optional($.uses_clause),
      optional($.where_clause),
    )),

    parameter_list: $ => seq(
      '(',
      sepTrailing($._parameter_list_element, ','),
      ')',
    ),

    _parameter_list_element: $ => choice($.parameter, $._spread_quote_splice),

    parameter: $ => choice(
      // spread parameter: `..A`, the parameters a shape lists
      seq('..', field('type', $._type)),
      // variadic parameter: `...`, the extra arguments of a C variadic function
      '...',
      // self parameter: [mut|mut?|var] [ref|own] self [: Type]
      // e.g., `self`, `mut self`, `mut? self`, `own self`, `var own self`, `ref self`
      seq(optional(choice('mut', 'mut?', 'var')), optional(choice('ref', 'own')), 'self', optional(seq(':', $._type))),
      // labeled parameter: [var|ref|own] label name : Type
      // e.g., `from sender: address`, `_ val: u256`, `var _ p: own Packed`
      seq(
        optional(choice('mut', 'var', 'ref', 'own')),
        field('label', choice($._contextual_identifier, '_')),
        field('name', choice($._quoted_name, '_')),
        ':',
        field('type', $._type),
      ),
      // unlabeled parameter: [var|ref|own] name : Type
      // e.g., `bar: i32`, `var baz: own u256`
      seq(
        optional(choice('mut', 'var', 'ref', 'own')),
        field('name', choice($._quoted_name, '_')),
        ':',
        field('type', $._type),
      ),
      // destructured parameter: _ pattern : Type
      // e.g., `_ (a, b): (u256, u256)`
      seq(
        '_',
        field('pattern', $._parameter_pattern),
        ':',
        field('type', $._type),
      ),
    ),

    // A pattern a parameter destructures with.
    _parameter_pattern: $ => choice(
      $.tuple_pattern,
      $.path_tuple_pattern,
      $.record_pattern,
    ),

    // Struct definition
    struct_definition: $ => seq(
      optional($.attribute_list),
      optional($.visibility),
      optional(alias($._carry_keyword, 'carry')),
      'struct',
      field('name', $._quoted_name),
      optional($.generic_param_list),
      choice(
        seq(
          optional($.where_clause),
          field('body', $.record_field_def_list),
        ),
        seq(
          field('body', $.tuple_field_def_list),
          optional($.where_clause),
        ),
      ),
    ),

    tuple_field_def_list: $ => seq(
      '(',
      sepTrailing($.tuple_field_def, ','),
      ')',
    ),

    tuple_field_def: $ => seq(
      optional($.attribute_list),
      optional($.visibility),
      field('type', $._type),
    ),

    record_field_def_list: $ => seq(
      '{',
      sepTrailing(choice($._record_field_def_item, $._spread_quote_splice), ','),
      '}',
    ),

    _record_field_def_item: $ => seq(
      optional($.attribute_list),
      $.record_field_def,
    ),

    record_field_def: $ => seq(
      optional($.visibility),
      optional('unsafe'),
      optional('mut'),
      field('name', $._quoted_name),
      ':',
      field('type', $._type),
    ),

    // Enum definition
    enum_definition: $ => seq(
      optional($.attribute_list),
      optional($.visibility),
      optional(alias($._carry_keyword, 'carry')),
      'enum',
      field('name', $._quoted_name),
      optional($.generic_param_list),
      optional($.where_clause),
      field('body', $.variant_def_list),
    ),

    variant_def_list: $ => seq(
      '{',
      sepTrailing(choice($.variant_def, $._spread_quote_splice), ','),
      '}',
    ),

    variant_def: $ => seq(
      optional($.attribute_list),
      field('name', $._quoted_name),
      optional(choice(
        $.tuple_type,
        $.record_field_def_list,
      )),
    ),

    // Contract definition
    contract_definition: $ => seq(
      optional($.attribute_list),
      optional($.visibility),
      'contract',
      field('name', $._quoted_name),
      optional($.uses_clause),
      '{',
      optional($.contract_fields),
      optional($.contract_init),
      repeat($.contract_recv),
      '}',
    ),

    contract_fields: $ => repeat1($._contract_field_item),

    _contract_field_item: $ => seq(
      choice(seq(optional($.attribute_list), $.record_field_def), $._spread_quote_splice),
      optional(','),
    ),

    contract_init: $ => seq(
      optional($.attribute_list),
      'init',
      $.parameter_list,
      optional($.uses_clause),
      field('body', $.block),
    ),

    contract_recv: $ => seq(
      optional($.attribute_list),
      'recv',
      optional(field('message_type', $.path)),
      $._recv_arm_list,
    ),

    _recv_arm_list: $ => seq('{', repeat(choice($.recv_arm, $._spread_quote_splice)), '}'),

    recv_arm: $ => seq(
      optional($.attribute_list),
      $.recv_arm_pattern,
      optional(seq('->', field('return_type', $._type))),
      optional($.uses_clause),
      optional(field('body', $.block)),
    ),

    recv_arm_pattern: $ => choice(
      $.wildcard_pattern,
      seq(
        field('name', choice($.identifier, $.path)),
        optional(prec.dynamic(1, seq(
          '{',
          sepTrailing($._record_pattern_field_element, ','),
          '}',
        ))),
      ),
    ),

    // Msg definition
    msg_definition: $ => seq(
      optional($.attribute_list),
      optional($.visibility),
      'msg',
      field('name', $._quoted_name),
      $._msg_variant_list,
    ),

    _msg_variant_list: $ => seq('{', sepTrailing(choice($.msg_variant, $._spread_quote_splice), ','), '}'),

    msg_variant: $ => seq(
      optional($.attribute_list),
      field('name', $._quoted_name),
      optional($.msg_variant_params),
      optional(seq('->', field('return_type', $._type))),
    ),

    msg_variant_params: $ => seq(
      '{',
      sepTrailing(choice($._record_field_def_item, $._spread_quote_splice), ','),
      '}',
    ),

    // Uses clause
    uses_clause: $ => seq(
      'uses',
      choice(
        $.uses_param_list,
        $.uses_param,
      ),
    ),

    uses_param_list: $ => prec.dynamic(2, prec(1, seq(
      '(',
      sepTrailing($._uses_list_element, ','),
      ')',
    ))),

    _uses_list_element: $ => choice($.uses_param, $._spread_quote_splice),

    uses_param: $ => prec.left(seq(
      optional(seq(
        field('name', choice($._quoted_name, '_')),
        ':',
      )),
      field('type', choice(
        $._non_mode_type,
        alias($._mutable_uses_type, $.mode_type),
      )),
    )),

    _mutable_uses_type: $ => seq(field('mode', choice('mut', 'mut?')), field('type', $._type)),

    // Trait definition
    trait_definition: $ => seq(
      optional($.attribute_list),
      optional($.visibility),
      optional('unsafe'),
      'trait',
      field('name', $._quoted_name),
      optional($.generic_param_list),
      optional($.super_trait_list),
      optional($.where_clause),
      field('body', $.trait_item_list),
    ),

    super_trait_list: $ => seq(
      ':',
      sep1($.trait_ref, '+'),
    ),

    trait_ref: $ => choice(
      prec.right(seq(
        $.path,
        optional($.generic_arg_list),
      )),
      $.fn_shape,
    ),

    // `Fn(own A, B) -> R`: the callable trait of a parameter list; `-> _`
    // leaves the result open
    fn_shape: $ => prec.right(seq(
      field('name', alias(choice('Fn', 'FnMut', 'FnOnce'), $.identifier)),
      field('params', $.tuple_type),
      optional(seq('->', field('return_type', choice($._type, '_')))),
    )),

    trait_item_list: $ => seq(
      '{',
      repeat(choice(
        alias($._member_function, $.function_definition),
        $.trait_type_item,
        $.trait_const_item,
        $.trait_uses_item,
        $._quote_splice,
        $.trait_shape_item,
      )),
      '}',
    ),

    // Associated shape: `shape Step`, or `shape Step = (own usize, D::Step)`
    trait_shape_item: $ => seq(
      optional($.attribute_list),
      'shape',
      field('name', $._quoted_name),
      optional(seq('=', $._type)),
    ),

    // Associated effect row: `uses E`, or `uses E = (store: mut Store)`
    trait_uses_item: $ => seq(
      optional($.attribute_list),
      'uses',
      field('name', $._quoted_name),
      optional(seq('=', choice($.uses_param_list, $.uses_param))),
    ),

    trait_type_item: $ => seq(
      optional($.attribute_list),
      'type',
      field('name', $._quoted_name),
      optional(seq(':', $.type_bound_list)),
      optional(seq('=', $._type)),
    ),

    trait_const_item: $ => seq(
      optional($.attribute_list),
      'const',
      field('name', $._quoted_name),
      ':',
      field('type', $._type),
      optional(seq('=', field('value', $._expression))),
    ),

    // Like trait_const_item, but inherent impl consts may carry a
    // visibility modifier.
    impl_const_item: $ => seq(
      optional($.attribute_list),
      optional($.visibility),
      'const',
      field('name', $._quoted_name),
      ':',
      field('type', $._type),
      optional(seq('=', field('value', $._expression))),
    ),

    // Impl block
    impl_block: $ => seq(
      optional($.attribute_list),
      'impl',
      optional($.generic_param_list),
      field('type', $._type),
      optional($.where_clause),
      field('body', $.impl_item_list),
    ),

    impl_trait: $ => seq(
      optional($.attribute_list),
      optional('unsafe'),
      'impl',
      optional($.generic_param_list),
      field('trait', $.trait_ref),
      'for',
      field('type', $._type),
      choice(
        seq(field('derive_provider', $.with_provider), optional($.where_clause), $._terminator),
        seq($.where_clause, field('derive_provider', $.with_provider), $._terminator),
        seq(optional($.where_clause), field('body', $.trait_item_list)),
      ),
    ),

    with_provider: $ => seq(
      'with',
      '(',
      field('provider', $._type),
      ')',
    ),

    impl_item_list: $ => seq(
      '{',
      repeat(choice($.function_definition, $.impl_const_item, $._quote_splice)),
      '}',
    ),

    // Type alias
    type_alias: $ => seq(
      optional($.attribute_list),
      optional($.visibility),
      'type',
      field('name', $._quoted_name),
      optional($.generic_param_list),
      '=',
      field('type', $._type),
    ),

    // Module definition
    mod_definition: $ => seq(
      optional($.attribute_list),
      optional($.visibility),
      'mod',
      field('name', $._quoted_name),
      choice(
        seq(field('generate_provider', $.with_provider), $._terminator),
        seq('=', field('generate_expr', $._expression), $._terminator),
        seq(
          '{',
          optional($.inner_attribute_list),
          repeat(choice($._item, $._terminated_quote_splice)),
          '}',
        ),
      ),
    ),

    // Extern block
    extern_block: $ => seq(
      optional($.attribute_list),
      'extern',
      '{',
      // An extern function has no body, so a block in its `where` clause is
      // always a condition.
      repeat(choice(alias($._function_signature, $.function_definition), $._quote_splice)),
      '}',
    ),

    // ==================== GENERICS ====================

    generic_param_list: $ => seq(
      $._generic_open,
      sepTrailing(
        choice(
          $.type_generic_param,
          $.const_generic_param,
          $.shape_generic_param,
          $.kind_generic_param,
        ),
        ',',
      ),
      '>',
    ),

    // `kind K`: an inferred kind variable on a trait or trait impl.
    // Matched as a contextual identifier followed by a binder name so `kind`
    // remains an ordinary identifier everywhere else in the grammar.
    kind_generic_param: $ => seq(
      field('keyword', 'kind'),
      field('name', choice(alias($._kind_name, $.identifier), $.quote_splice)),
    ),

    // `shape A`: a callable's parameter list
    shape_generic_param: $ => seq(
      'shape',
      field('name', $._quoted_name),
    ),

    type_generic_param: $ => seq(
      field('name', $._quoted_name),
      optional(seq(':', $.type_bound_list)),
      optional(seq('=', field('default', $._type))),
    ),

    const_generic_param: $ => seq(
      'const',
      field('name', $._quoted_name),
      ':',
      field('type', $._type),
      optional(seq('=', field('default', choice($.block, $.literal)))),
    ),

    type_bound_list: $ => choice(
      $.type_bound,
      prec.right(PREC.UNARY + 1, seq($.type_bound_list, '+', $.type_bound)),
    ),

    type_bound: $ => choice(
      // A trait path and a callable shape take the same bound prefixes.
      seq(optional(choice('mut', 'mut?', '?')), choice(
        prec.right(PREC.PATH + 5, seq($.path, optional($.generic_arg_list))),
        $.fn_shape,
      )),
      // Kind bound: * -> * -> *, (* -> *) -> *, etc.
      $.kind_bound,
    ),

    kind_bound: $ => prec.right(choice(
      seq(alias($._kind_star, '*'), optional($._kind_arrow)),
      seq(
        alias($._kind_open, '('),
        $._kind_expression,
        alias($._kind_close, ')'),
        optional($._kind_arrow),
      ),
      seq(alias($._kind_arrow_name, $.identifier), $._kind_arrow),
    )),

    _kind_arrow: $ => seq('->', $._kind_expression),

    _kind_expression: $ => choice($.kind_bound, alias($._kind_name, $.identifier)),

    // Uses external scanner token _generic_open instead of '<' to avoid
    // precedence conflict with binary_expression's '<' operator.
    // The scanner uses lookahead to decide: if a matching '>' is found
    // before any token that can't appear in generics (like '{' or ';'),
    // it's a generic; otherwise it's comparison and the parser's built-in
    // lexer matches '<' for binary_expression.
    generic_arg_list: $ => seq(
      $._generic_open,
      sepTrailing($._generic_arg, ','),
      '>',
    ),

    // A generic argument can start with a structural kind or an arrow from
    // a built-in kind. The rest follows the bound grammar.
    kind_generic_arg: $ => seq($._kind_generic_start, $.kind_bound),

    _generic_arg: $ => choice(
      $.kind_generic_arg,
      $.assoc_type_generic_arg,
      $.mode_generic_arg,
      $.infer_generic_arg,
      $._type,
      $._spread_quote_splice,
      // Const generic args: block expressions like {3 + 4} and literals
      $.block,
      $.literal,
    ),

    // `ref` or `mut`: the mode an associated shape is named at, `D::Step<ref>`
    mode_generic_arg: $ => choice('ref', 'mut'),

    // `_`: a generic argument a call infers, `f<_, u8>(x)`
    infer_generic_arg: $ => '_',

    // `Item = T`, or an associated shape at a mode, `Step<ref> = ref T`
    assoc_type_generic_arg: $ => seq(
      field('name', $._quoted_name),
      optional(field('mode', $.generic_arg_list)),
      '=',
      field('type', $._type),
    ),

    where_clause: $ => seq(
      'where',
      sep1(choice($.where_predicate, $.where_const_predicate, $._quote_splice), ','),
      optional(','),
    ),

    where_predicate: $ => seq(
      $._type,
      ':',
      $.type_bound_list,
    ),

    // What the scanner reports before a `{` that follows an expression: where a
    // record expression could continue the expression, the same token precedes
    // the brace of a block (a condition, a scrutinee, an iterable, a `where`
    // predicate), so that both readings stay possible until the braces are read.
    _record_brace_before_block: $ => choice($._record_brace, $._record_brace_misplaced),

    // A const condition reads an expression the way an `if` condition does,
    // without a record literal, whose `{` would be the item's.
    where_const_predicate: $ => seq($._condition_no_let, optional($._record_brace_before_block)),

    // ==================== TYPES ====================

    _type: $ => choice($._non_mode_type, $.mode_type),

    _non_mode_type: $ => choice(
      $.quote_splice,
      $.path_type,
      $.call_type,
      $.if_expression,
      $.match_expression,
      $.trait_family_type,
      $.tuple_type,
      $.array_type,
      $.pointer_type,
      $.self_type,
      $.never_type,
      $.qualified_path_type,
    ),

    trait_family_type: $ => seq('trait', $.trait_ref),

    // Mode-prefixed type: ref Foo, mut Foo, mut? Foo, own Foo
    mode_type: $ => seq(
      field('mode', choice('ref', 'mut', 'mut?', 'own')),
      field('type', $._type),
    ),

    // Qualified path: <Type as Trait>::AssocType
    qualified_path_type: $ => prec.right(seq(
      $._generic_open,
      field('type', $._type),
      'as',
      field('trait', $.trait_ref),
      '>',
      repeat1(seq('::', field('name', $._quoted_name))),
    )),

    path_type: $ => choice(
      prec.right(PREC.PATH + 5, seq($.path, optional($.generic_arg_list))),
      seq($.scoped_path, optional($.generic_arg_list)),
    ),

    tuple_type: $ => seq(
      '(',
      sepTrailing(choice($._type, $._spread_quote_splice), ','),
      ')',
    ),

    array_type: $ => seq(
      '[',
      field('element', $._type),
      ';',
      field('length', $._expression),
      ']',
    ),

    pointer_type: $ => seq(
      choice('*', '**'),
      $._type,
    ),

    self_type: $ => 'Self',

    never_type: $ => '!',

    // ==================== EXPRESSIONS ====================

    _expression: $ => choice(
      $.quote_expression,
      $.quote_splice,
      $.binary_expression,
      $.unary_expression,
      $.cast_expression,
      $.call_expression,
      $.macro_call_expression,
      $.method_call_expression,
      $.instantiation_expression,
      $.field_expression,
      $.index_expression,
      $.try_expression,
      // Path expressions: identifier and scoped paths directly in expression
      prec.left($._contextual_identifier),
      $.scoped_path,
      'self',
      'Self',
      'super',
      'ingot',
      $.record_expression,
      $.tuple_expression,
      $.array_expression,
      $.array_repeat_expression,
      $.paren_expression,
      $.literal,
      $.if_expression,
      $.match_expression,
      $.with_expression,
      $.unsafe_expression,
      $.closure_expression,
      $.block,
      $.assignment_expression,
      $.augmented_assignment_expression,
      $.range_expression,
      $.qualified_path_expression,
      $.mode_expression,
    ),

    // Mode expression: mut expr, ref expr, own expr
    // Creates a borrow/move of the given expression.
    // e.g., `mut x`, `ref s.v`, `let p = mut foo`
    mode_expression: $ => prec(PREC.UNARY, seq(
      field('mode', choice('mut', 'mut?', 'ref', 'own')),
      field('value', $._expression),
    )),

    // Qualified path in expression context: <T as Trait>::method(args)
    qualified_path_expression: $ => prec.right(seq(
      $._generic_open,
      field('type', $._type),
      'as',
      field('trait', $.trait_ref),
      '>',
      repeat1(seq('::', field('name', $._quoted_name))),
    )),

    binary_expression: $ => {
      const table = [
        [PREC.OR, '||'],
        [PREC.AND, '&&'],
        [PREC.COMPARE, choice('==', '!=', $._comparison_lt, '>', '<=', '>=')],
        [PREC.BITOR, '|'],
        [PREC.BITXOR, '^'],
        [PREC.BITAND, '&'],
        [PREC.SHIFT, choice('<<', '>>')],
        [PREC.ADD, choice('+', '-')],
        [PREC.MUL, choice('*', '/', '%')],
      ];

      return choice(
        ...table.map(([precedence, operator]) =>
          prec.left(precedence, seq(
            field('left', $._expression),
            field('operator', operator),
            field('right', $._expression),
          ))
        ),
        // ** is right-associative
        prec.right(PREC.EXP, seq(
          field('left', $._expression),
          field('operator', '**'),
          field('right', $._expression),
        )),
      );
    },

    // Condition binary expressions without `||`.
    // Used by let-chains so unparenthesized `||` is rejected whenever
    // a `let` condition is part of the chain.
    condition_binary_expression_no_or: $ => {
      const table = [
        [PREC.AND, '&&'],
        [PREC.COMPARE, choice('==', '!=', $._comparison_lt, '>', '<=', '>=')],
        [PREC.BITOR, '|'],
        [PREC.BITXOR, '^'],
        [PREC.BITAND, '&'],
        [PREC.SHIFT, choice('<<', '>>')],
        [PREC.ADD, choice('+', '-')],
        [PREC.MUL, choice('*', '/', '%')],
      ];

      return choice(
        ...table.map(([precedence, operator]) =>
          prec.left(precedence, seq(
            field('left', $._condition_no_or),
            field('operator', operator),
            field('right', $._condition_no_or),
          ))
        ),
        // ** is right-associative
        prec.right(PREC.EXP, seq(
          field('left', $._condition_no_or),
          field('operator', '**'),
          field('right', $._condition_no_or),
        )),
      );
    },

    // Condition binary expressions used in places where `let` conditions
    // are not allowed (`for .. in`, `match` scrutinee, `||` chains).
    condition_binary_expression_no_or_no_let: $ => {
      const table = [
        [PREC.AND, '&&'],
        [PREC.COMPARE, choice('==', '!=', $._comparison_lt, '>', '<=', '>=')],
        [PREC.BITOR, '|'],
        [PREC.BITXOR, '^'],
        [PREC.BITAND, '&'],
        [PREC.SHIFT, choice('<<', '>>')],
        [PREC.ADD, choice('+', '-')],
        [PREC.MUL, choice('*', '/', '%')],
      ];

      return choice(
        ...table.map(([precedence, operator]) =>
          prec.left(precedence, seq(
            field('left', $._condition_no_or_no_let),
            field('operator', operator),
            field('right', $._condition_no_or_no_let),
          ))
        ),
        // ** is right-associative
        prec.right(PREC.EXP, seq(
          field('left', $._condition_no_or_no_let),
          field('operator', '**'),
          field('right', $._condition_no_or_no_let),
        )),
      );
    },

    // let-condition rhs follows the compiler parser's higher minimum
    // precedence and therefore excludes top-level `&&` / `||`.
    condition_binary_expression_let_value: $ => {
      const table = [
        [PREC.COMPARE, choice('==', '!=', $._comparison_lt, '>', '<=', '>=')],
        [PREC.BITOR, '|'],
        [PREC.BITXOR, '^'],
        [PREC.BITAND, '&'],
        [PREC.SHIFT, choice('<<', '>>')],
        [PREC.ADD, choice('+', '-')],
        [PREC.MUL, choice('*', '/', '%')],
      ];

      return choice(
        ...table.map(([precedence, operator]) =>
          prec.left(precedence, seq(
            field('left', $._condition_let_value),
            field('operator', operator),
            field('right', $._condition_let_value),
          ))
        ),
        // ** is right-associative
        prec.right(PREC.EXP, seq(
          field('left', $._condition_let_value),
          field('operator', '**'),
          field('right', $._condition_let_value),
        )),
      );
    },

    unary_expression: $ => prec(PREC.UNARY, seq(
      field('operator', choice('!', '-', '~', '+', '*')),
      field('operand', $._expression),
    )),

    cast_expression: $ => prec.left(PREC.CAST, seq(
      field('value', $._expression),
      'as',
      field('type', $._type),
    )),

    call_expression: $ => prec(PREC.POSTFIX, seq(
      field('function', $._expression),
      field('arguments', $.call_arg_list),
    )),

    macro_call_expression: $ => prec(PREC.POSTFIX, seq(
      field('function', $._expression),
      '!',
      field('arguments', $.call_arg_list),
    )),

    // Generic instantiation without turbofish: expr<Type>
    // Used for patterns like `evm.create2<Coin>(args)` where:
    // - `evm.create2` is a field_expression
    // - `<Coin>` is the generic_arg_list wrapped in instantiation_expression
    // - `(args)` is the call_expression wrapping the instantiation_expression
    // No precedence conflict with binary_expression's '<' because
    // generic_arg_list uses the external _generic_open token (not '<').
    // The external scanner disambiguates via lookahead.
    instantiation_expression: $ => prec(PREC.POSTFIX, seq(
      field('value', $._expression),
      field('type_arguments', $.generic_arg_list),
    )),

    method_call_expression: $ => choice(
      // With turbofish generics: obj.method::<T>(args)
      prec.left(PREC.POSTFIX + 1, seq(
        field('value', $._expression),
        '.',
        field('method', $.identifier),
        '::',
        $.generic_arg_list,
        field('arguments', $.call_arg_list),
      )),
      // Without generics: obj.method(args)
      prec.left(PREC.POSTFIX, seq(
        field('value', $._expression),
        '.',
        field('method', $.identifier),
        field('arguments', $.call_arg_list),
      )),
    ),

    field_expression: $ => prec.left(PREC.POSTFIX, seq(
      field('value', $._expression),
      '.',
      field('field', choice($.identifier, $.integer_literal, $.quote_splice)),
    )),

    try_expression: $ => prec(PREC.POSTFIX, seq(
      field('value', $._expression),
      '?',
    )),

    index_expression: $ => prec(PREC.POSTFIX, seq(
      field('value', $._expression),
      '[',
      field('index', $._expression),
      ']',
    )),

    // scoped_path: used in expressions, types, and patterns
    // Left side uses _path for recursive qualification.
    // Also supports generic args on intermediate segments: Foo<T>::method,
    // and computed type roots: rpow(Pair, 3)::fft, (if cond { A } else { B })::new
    scoped_path: $ => choice(
      prec(1, seq(
        field('path', $._path),
        '::',
        field('name', choice($._quoted_name, 'self', 'Self', 'super', 'ingot')),
      )),
      // Generic path segment: Foo<T>::name, Self::Ptr<T>::name
      prec(1, seq(
        field('path', $._path),
        field('type_arguments', $.generic_arg_list),
        '::',
        field('name', choice($._quoted_name, 'self', 'Self', 'super', 'ingot')),
      )),
      // Computed call path root: rpow(Pair, 3)::fft, rpow(Pair, 1)<u256>::make
      prec(1, seq(
        field('path', $._path),
        optional(field('callee_type_arguments', $.generic_arg_list)),
        field('arguments', $.call_arg_list),
        optional(field('type_arguments', $.generic_arg_list)),
        '::',
        field('name', choice($._contextual_identifier, 'self', 'Self', 'super', 'ingot')),
      )),
      // Parenthesized computed type root: (if cond { A } else { B })::new
      prec(1, seq(
        field('path', $.paren_type_root),
        '::',
        field('name', choice($._contextual_identifier, 'self', 'Self', 'super', 'ingot')),
      )),
    ),

    paren_type_root: $ => seq('(', $._type, ')'),

    call_type: $ => seq(
      choice($.path_type, $.qualified_path_type),
      $.call_arg_list,
      optional($.generic_arg_list),
    ),

    record_expression: $ => prec.dynamic(-1, prec(-1, seq(
      field('type', choice($.path, $.scoped_path)),
      optional(field('type_arguments', $.generic_arg_list)),
      choice(
        $._record_brace,
        seq($._record_brace_misplaced, '}'),
      ),
      field('body', $.record_field_list),
    ))),

    record_field_list: $ => seq(
      '{',
      sepTrailing($.record_field, ','),
      '}',
    ),

    record_field: $ => choice(
      seq(
        field('name', $._quoted_name),
        ':',
        field('value', $._expression),
      ),
      field('value', choice($._contextual_identifier, $.quote_splice)),
    ),

    // A list splice makes the parentheses a tuple, as in the compiler's parser:
    // `(${..xs})` is a tuple expression, while `(${x})` is a parenthesized one.
    tuple_expression: $ => seq(
      '(',
      optional(choice(
        seq(
          choice($._expression, $._spread_quote_splice),
          ',',
          sepTrailing(choice($._expression, $._spread_quote_splice), ','),
        ),
        $._spread_quote_splice,
      )),
      ')',
    ),

    array_expression: $ => seq(
      '[',
      sepTrailing(choice($._expression, $._spread_quote_splice), ','),
      ']',
    ),

    array_repeat_expression: $ => seq(
      '[',
      field('value', $._expression),
      ';',
      field('length', $._expression),
      ']',
    ),

    paren_expression: $ => seq(
      '(',
      $._expression,
      ')',
    ),

    // In condition position `quote` is a variable, as in the compiler's
    // parser, which reads a quotation only where a record may be initialized:
    // `if quote { .. }` tests the variable. The forms below repeat the unary,
    // cast, postfix, assignment, range and mode forms of `_expression` over
    // operands that cannot start a quotation, so that the scanner is not asked
    // for the quote keyword where a condition starts. They are aliased to the
    // node names of the ordinary forms.
    _condition_operand: $ => choice(
      $.quote_splice,
      alias($._condition_unary_expression, $.unary_expression),
      alias($._condition_cast_expression, $.cast_expression),
      alias($._condition_call_expression, $.call_expression),
      alias($._condition_macro_call_expression, $.macro_call_expression),
      alias($._condition_method_call_expression, $.method_call_expression),
      alias($._condition_instantiation_expression, $.instantiation_expression),
      alias($._condition_field_expression, $.field_expression),
      alias($._condition_index_expression, $.index_expression),
      alias($._condition_try_expression, $.try_expression),
      prec.left($._contextual_identifier),
      $.scoped_path,
      'self',
      'Self',
      'super',
      'ingot',
      $.tuple_expression,
      $.array_expression,
      $.array_repeat_expression,
      $.paren_expression,
      $.literal,
      $.if_expression,
      $.match_expression,
      $.with_expression,
      $.unsafe_expression,
      $.block,
      $.qualified_path_expression,
      alias($._condition_mode_expression, $.mode_expression),
    ),

    _condition_unary_expression: $ => prec(PREC.UNARY, seq(
      field('operator', choice('!', '-', '~', '+', '*')),
      field('operand', $._condition_operand),
    )),

    _condition_cast_expression: $ => prec.left(PREC.CAST, seq(
      field('value', $._condition_operand),
      'as',
      field('type', $._type),
    )),

    _condition_call_expression: $ => prec(PREC.POSTFIX, seq(
      field('function', $._condition_operand),
      field('arguments', $.call_arg_list),
    )),

    _condition_macro_call_expression: $ => prec(PREC.POSTFIX, seq(
      field('function', $._condition_operand),
      '!',
      field('arguments', $.call_arg_list),
    )),

    _condition_instantiation_expression: $ => prec(PREC.POSTFIX, seq(
      field('value', $._condition_operand),
      field('type_arguments', $.generic_arg_list),
    )),

    _condition_method_call_expression: $ => choice(
      prec.left(PREC.POSTFIX + 1, seq(
        field('value', $._condition_operand),
        '.',
        field('method', $.identifier),
        '::',
        $.generic_arg_list,
        field('arguments', $.call_arg_list),
      )),
      prec.left(PREC.POSTFIX, seq(
        field('value', $._condition_operand),
        '.',
        field('method', $.identifier),
        field('arguments', $.call_arg_list),
      )),
    ),

    _condition_field_expression: $ => prec.left(PREC.POSTFIX, seq(
      field('value', $._condition_operand),
      '.',
      field('field', choice($.identifier, $.integer_literal, $.quote_splice)),
    )),

    _condition_try_expression: $ => prec(PREC.POSTFIX, seq(
      field('value', $._condition_operand),
      '?',
    )),

    _condition_index_expression: $ => prec(PREC.POSTFIX, seq(
      field('value', $._condition_operand),
      '[',
      field('index', $._expression),
      ']',
    )),

    _condition_mode_expression: $ => prec(PREC.UNARY, seq(
      field('mode', choice('mut', 'mut?', 'ref', 'own')),
      field('value', $._condition_operand),
    )),

    _condition_assignment_expression: $ => prec.right(PREC.ASSIGN, seq(
      field('left', $._condition_operand),
      '=',
      field('right', $._expression),
    )),

    _condition_augmented_assignment_expression: $ => prec.right(PREC.ASSIGN, seq(
      field('left', $._condition_operand),
      field('operator', choice('+=', '-=', '*=', '/=', '%=', '**=', '|=', '&=', '^=', '<<=', '>>=')),
      field('right', $._expression),
    )),

    // The start of a range in condition position holds binary operators over
    // operands, as an ordinary range start does: `for i in n + 1..m`.
    _condition_range_start: $ => choice(
      $._condition_operand,
      alias($._condition_start_binary_expression, $.binary_expression),
    ),

    _condition_start_binary_expression: $ => {
      const table = [
        [PREC.OR, '||'],
        [PREC.AND, '&&'],
        [PREC.COMPARE, choice('==', '!=', $._comparison_lt, '>', '<=', '>=')],
        [PREC.BITOR, '|'],
        [PREC.BITXOR, '^'],
        [PREC.BITAND, '&'],
        [PREC.SHIFT, choice('<<', '>>')],
        [PREC.ADD, choice('+', '-')],
        [PREC.MUL, choice('*', '/', '%')],
      ];

      return choice(
        ...table.map(([precedence, operator]) =>
          prec.left(precedence, seq(
            field('left', $._condition_range_start),
            field('operator', operator),
            field('right', $._condition_range_start),
          ))
        ),
        prec.right(PREC.EXP, seq(
          field('left', $._condition_range_start),
          field('operator', '**'),
          field('right', $._condition_range_start),
        )),
      );
    },

    _condition_range_expression: $ => prec.left(PREC.RANGE, seq(
      field('start', $._condition_range_start),
      '..',
      field('end', $._expression),
    )),

    // Condition expression atoms excluding let-conditions and condition-specific
    // binary operator nodes.
    _condition_atom_no_let: $ => choice(
      $.quote_splice,
      alias($._condition_unary_expression, $.unary_expression),
      alias($._condition_cast_expression, $.cast_expression),
      alias($._condition_call_expression, $.call_expression),
      alias($._condition_macro_call_expression, $.macro_call_expression),
      alias($._condition_method_call_expression, $.method_call_expression),
      alias($._condition_instantiation_expression, $.instantiation_expression),
      alias($._condition_field_expression, $.field_expression),
      alias($._condition_index_expression, $.index_expression),
      alias($._condition_try_expression, $.try_expression),
      prec.left($._contextual_identifier),
      $.scoped_path,
      'self',
      'Self',
      'super',
      'ingot',
      // NOTE: record_expression is deliberately excluded here
      $.tuple_expression,
      $.array_expression,
      $.array_repeat_expression,
      $.paren_expression,
      $.literal,
      $.if_expression,
      $.match_expression,
      $.with_expression,
      $.unsafe_expression,
      $.block,
      alias($._condition_assignment_expression, $.assignment_expression),
      alias($._condition_augmented_assignment_expression, $.augmented_assignment_expression),
      alias($._condition_range_expression, $.range_expression),
      $.qualified_path_expression,
      alias($._condition_mode_expression, $.mode_expression),
    ),

    // Condition expression atoms, including let-conditions.
    _condition_atom: $ => choice(
      $._condition_atom_no_let,
      $.let_condition,
    ),

    // Condition expressions without top-level `||`.
    _condition_no_or: $ => choice(
      $.condition_binary_expression_no_or,
      $._condition_atom,
    ),

    // No-let condition expressions without top-level `||`.
    _condition_no_or_no_let: $ => choice(
      $.condition_binary_expression_no_or_no_let,
      $._condition_atom_no_let,
    ),

    // No-let condition expressions with `||`.
    condition_or_expression_no_let: $ => prec.left(PREC.OR, seq(
      field('left', $._condition_no_let),
      field('operator', '||'),
      field('right', $._condition_no_or_no_let),
    )),

    // Condition expressions where `let` is never allowed.
    _condition_no_let: $ => choice(
      $.condition_or_expression_no_let,
      $._condition_no_or_no_let,
    ),

    // Full condition expression used by `if`/`while`.
    _condition: $ => choice(
      $.condition_or_expression_no_let,
      $._condition_no_or,
    ),

    // let-condition rhs allows tighter operators but excludes top-level `&&`
    // and `||` to match compiler parsing behavior.
    _condition_let_value: $ => choice(
      $.quote_splice,
      $.condition_binary_expression_let_value,
      alias($._condition_unary_expression, $.unary_expression),
      alias($._condition_cast_expression, $.cast_expression),
      alias($._condition_call_expression, $.call_expression),
      alias($._condition_macro_call_expression, $.macro_call_expression),
      alias($._condition_method_call_expression, $.method_call_expression),
      alias($._condition_instantiation_expression, $.instantiation_expression),
      alias($._condition_field_expression, $.field_expression),
      alias($._condition_index_expression, $.index_expression),
      alias($._condition_try_expression, $.try_expression),
      prec.left($._contextual_identifier),
      $.scoped_path,
      'self',
      'Self',
      'super',
      'ingot',
      $.tuple_expression,
      $.array_expression,
      $.array_repeat_expression,
      $.paren_expression,
      $.literal,
      $.if_expression,
      $.match_expression,
      $.with_expression,
      $.unsafe_expression,
      $.block,
      $.qualified_path_expression,
      alias($._condition_mode_expression, $.mode_expression),
    ),

    // Destructuring condition for `if`/`while` condition chains.
    // `let` participates in `&&` chains only. Mixing with unparenthesized
    // `||` is rejected at the grammar level.
    let_condition: $ => prec.left(PREC.AND, seq(
      'let',
      field('pattern', $._pattern),
      '=',
      field('value', $._condition_let_value),
    )),

    if_expression: $ => prec.right(seq(
      'if',
      field('condition', $._condition),
      optional($._record_brace_before_block),
      prec.dynamic(1, field('consequence', $.block)),
      optional(seq(
        'else',
        field('alternative', choice($.if_expression, $.block)),
      )),
    )),

    match_expression: $ => seq(
      'match',
      field('value', $._condition_no_let),
      optional($._record_brace_before_block),
      field('body', $.match_arm_list),
    ),

    match_arm_list: $ => seq(
      '{',
      repeat(choice($.match_arm, $._match_arm_splice)),
      '}',
    ),

    // A match expression already establishes the arm-list position. At the
    // quotation root a concrete arm is needed to distinguish it from a block.
    _quoted_match_arm_list: $ => seq(
      '{',
      repeat($._match_arm_splice),
      $.match_arm,
      repeat(choice($.match_arm, $._match_arm_splice)),
      '}',
    ),

    _match_arm_splice: $ => seq($._quote_splice, choice(',', $._terminator)),

    match_arm: $ => seq(
      field('pattern', $._pattern),
      '=>',
      field('value', choice(
        $._expression,
        $.match_arm_return,
        $.match_arm_yield,
        $.match_arm_break,
        $.match_arm_continue,
      )),
      choice(',', $._terminator),
    ),

    // Statement-like keywords allowed in match arm bodies.
    // These mirror return/break/continue_statement but without a trailing
    // terminator (the match_arm rule already handles that).
    match_arm_return: $ => prec.right(seq(
      'return',
      optional(field('value', $._expression)),
    )),

    match_arm_yield: $ => seq('yield', field('value', $._expression)),

    match_arm_break: $ => 'break',

    match_arm_continue: $ => 'continue',

    quote_expression: $ => choice(
      seq(
        alias($._quote_keyword, 'quote'),
        $._quote_enter,
        field('body', choice(alias($._quote_block, $.block), $.quote_pattern, $.quote_where, alias($._quoted_match_arm_list, $.match_arm_list), $.quote_members, $.quote_items)),
        $._quote_leave,
      ),
      // `quote type { T, ${t}, ${..ts} }`
      seq(
        alias($._quote_keyword, 'quote'),
        choice(
          seq('type', $._quote_enter, field('body', $.quote_type_list)),
          seq('params', $._quote_enter, field('body', $.quote_param_list)),
          seq('fields', $._quote_enter, field('body', $.record_field_def_list)),
          seq('variants', $._quote_enter, field('body', $.variant_def_list)),
          seq('msg_variants', $._quote_enter, field('body', alias($._msg_variant_list, $.msg_variant_list))),
          seq('recv_arms', $._quote_enter, field('body', alias($._recv_arm_list, $.recv_arm_list))),
          seq('uses', $._quote_enter, field('body', $.quote_uses_list)),
          seq('stmts', $._quote_enter, field('body', $.quote_statement_list)),
          seq('pat_fields', $._quote_enter, field('body', $.quote_pattern_field_list)),
        ),
        $._quote_leave,
      ),
    ),

    quote_param_list: $ => seq('{', sepTrailing($._parameter_list_element, ','), '}'),

    quote_type_list: $ => seq('{', sepTrailing(choice($._type, $._spread_quote_splice), ','), '}'),

    quote_uses_list: $ => seq('{', sepTrailing($._uses_list_element, ','), '}'),

    quote_statement_list: $ => seq(
      '{',
      repeat(choice($._statement, alias($.quote_spread_statement, $.expression_statement))),
      '}',
    ),

    quote_pattern_field_list: $ => seq('{', sepTrailing($._record_pattern_field_element, ','), '}'),

    // A quote body that reads only as a pattern, such as `(_, mut y)`, is a
    // pattern. A body that reads both ways is a block, such as `Some(v)` or a
    // mode-headed `mut x`, unless it holds a wildcard or a rest pattern, which
    // mark pattern syntax as in the compiler's parser: their weight (below)
    // outweighs this rule's negative precedence.
    quote_pattern: $ => prec.dynamic(-1, seq('{', $._pattern, '}')),

    quote_where: $ => seq('{', $.where_clause, '}'),

    // Required signatures and associated members are permitted at the
    // quotation boundary, even where ordinary blocks require definitions.
    // A body whose only member is `type A = T` also reads as a block of items,
    // where it is a type alias, as the compiler reads it: a member has no `=`
    // or generic parameters. The block wins that tie.
    quote_members: $ => prec.dynamic(-1, seq(
      '{',
      repeat(choice($._item, $._terminated_quote_splice)),
      $._quoted_member,
      repeat(choice($._item, $._terminated_quote_splice, $._quoted_member)),
      '}',
    )),

    _terminated_quote_splice: $ => seq($._quote_splice, $._terminator),

    _quoted_member: $ => choice(
      seq(alias($._function_signature, $.function_definition), $._quote_signature_end),
      $.trait_type_item,
      $.trait_uses_item,
      $.trait_shape_item,
    ),

    _quoted_name: $ => choice($._contextual_identifier, $.quote_splice),

    // Only list productions can use the marked form. Both forms expose the
    // same named syntax node, with the spread field present only here.
    _spread_quote_splice: $ => alias($._marked_quote_splice, $.quote_splice),

    _marked_quote_splice: $ => seq(
      alias($._quote_splice_start, '$'),
      '{',
      field('spread', '..'),
      field('value', $._expression),
      '}',
    ),

    _quote_splice: $ => choice($.quote_splice, $._spread_quote_splice),

    quote_splice: $ => seq(alias($._quote_splice_start, '$'), '{', field('value', $._expression), '}'),
    // The body of a quotation that is a list of items and splices: splices, then
    // an item, as the compiler's parser reads it. An item list is required
    // when a list splice stands among the items.
    quote_items: $ => prec.dynamic(-1, seq(
      '{',
      repeat($._quote_item_splice),
      $._item,
      repeat(choice($._item, $._quote_item_splice)),
      '}',
    )),

    // A splice among items reads as the statement that a splice of one item is.
    _quote_item_splice: $ => choice(
      alias($.quote_splice_statement, $.expression_statement),
      alias($.quote_spread_statement, $.expression_statement),
    ),

    quote_splice_statement: $ => seq($.quote_splice, $._terminator),

    quote_spread_statement: $ => seq($._spread_quote_splice, $._terminator),

    with_expression: $ => seq(
      'with',
      field('params', $.with_param_list),
      field('body', $.block),
    ),

    unsafe_expression: $ => seq(
      'unsafe',
      field('body', $.block),
    ),

    // Closure: |x| x + 1, |acc: own, x: u256| -> u256 { acc + x }, || true
    // The body extends as far as possible.
    closure_expression: $ => prec.right(seq(
      choice('||', seq('|', sepTrailing($.closure_parameter, ','), '|')),
      optional(seq('->', field('return_type', $._type))),
      field('body', $._expression),
    )),

    // A closure parameter's type, or the type after its mode, may be omitted:
    // `x`, `x: own`, `x: own u256`, `x: u256`, `(a, b)`.
    closure_parameter: $ => seq(
      choice(
        seq(optional('mut'), field('name', choice($._contextual_identifier, '_'))),
        field('pattern', $._parameter_pattern),
      ),
      optional(seq(':', field('type', choice($._type, $.closure_mode)))),
    ),

    closure_mode: $ => choice('own', 'mut', 'mut?', 'ref'),

    with_param_list: $ => seq(
      '(',
      sepTrailing($.with_param, ','),
      ')',
    ),

    with_param: $ => choice(
      // Key = Value, where Key can be a generic type like Storage<u8>
      seq(
        field('key', $.path),
        optional($.generic_arg_list),
        '=',
        field('value', $._expression),
      ),
      field('value', $._expression),
    ),

    assignment_expression: $ => prec.right(PREC.ASSIGN, seq(
      field('left', $._expression),
      '=',
      field('right', $._expression),
    )),

    augmented_assignment_expression: $ => prec.right(PREC.ASSIGN, seq(
      field('left', $._expression),
      field('operator', choice('+=', '-=', '*=', '/=', '%=', '**=', '|=', '&=', '^=', '<<=', '>>=')),
      field('right', $._expression),
    )),

    range_expression: $ => prec.left(PREC.RANGE, seq(
      field('start', $._expression),
      '..',
      field('end', $._expression),
    )),

    call_arg_list: $ => seq(
      '(',
      sepTrailing($.call_arg, ','),
      ')',
    ),

    call_arg: $ => choice(
      seq(
        field('label', $._quoted_name),
        ':',
        field('value', $._expression),
      ),
      field('value', choice($._expression, $._spread_quote_splice)),
    ),

    // ==================== STATEMENTS ====================

    _statement: $ => choice(
      $.let_statement,
      $.for_statement,
      $.while_statement,
      $.loop_statement,
      $.return_statement,
      $.yield_statement,
      $.break_statement,
      $.continue_statement,
      $.expression_statement,
    ),

    block: $ => seq(
      '{',
      repeat(choice($._statement, $._item, alias($.quote_spread_statement, $.expression_statement))),
      '}',
    ),

    // An unheaded quotation's root block admits scalar expression splices.
    // A spread at that boundary needs an item, an arm or an explicit list head.
    _quote_block: $ => seq('{', repeat(choice($._statement, $._item)), '}'),

    let_statement: $ => seq(
      choice('let', 'var'),
      field('name', $._pattern),
      optional(seq(':', field('type', $._type))),
      optional(seq(
        '=',
        field('value', $._expression),
        optional(seq('else', field('alternative', $.block))),
      )),
      $._terminator,
    ),

    for_statement: $ => seq(
      'for',
      field('pattern', $._pattern),
      'in',
      field('iterable', $._condition_no_let),
      optional($._record_brace_before_block),
      prec.dynamic(1, field('body', $.block)),
    ),

    while_statement: $ => seq(
      'while',
      field('condition', $._condition),
      optional($._record_brace_before_block),
      prec.dynamic(1, field('body', $.block)),
    ),

    loop_statement: $ => seq(
      'loop',
      prec.dynamic(1, field('body', $.block)),
    ),

    return_statement: $ => prec.right(seq(
      'return',
      optional(field('value', $._expression)),
      $._terminator,
    )),

    yield_statement: $ => seq(
      'yield',
      field('value', $._expression),
      $._terminator,
    ),

    break_statement: $ => seq('break', $._terminator),

    continue_statement: $ => seq('continue', $._terminator),

    expression_statement: $ => seq($._expression, $._terminator),

    // ==================== PATTERNS ====================

    _pattern: $ => choice(
      $.quote_splice,
      $.wildcard_pattern,
      $.rest_pattern,
      $.literal_pattern,
      $.identifier_pattern,
      $.mut_pattern,
      $.maybe_mut_pattern,
      $.ref_pattern,
      $.var_pattern,
      $.tuple_pattern,
      $.path_pattern,
      $.path_tuple_pattern,
      $.record_pattern,
      $.or_pattern,
    ),

    // `_` also reads as an identifier in this grammar's expressions; the
    // weight keeps a quote body that holds it a pattern (see quote_pattern).
    wildcard_pattern: $ => prec.dynamic(2, '_'),

    rest_pattern: $ => prec.dynamic(2, '..'),

    literal_pattern: $ => choice(
      $.integer_literal,
      $.string_literal,
      $.byte_literal,
      $.boolean_literal,
      seq('-', $.integer_literal),
    ),

    identifier_pattern: $ => prec(-1, $._contextual_identifier),

    // Mutable binding in pattern: `Some(mut t)`, `Foo { mut x }`
    mut_pattern: $ => prec(1, seq('mut', $._pattern)),

    // Binding at the item's mode in pattern: `Some(mut? t)`
    maybe_mut_pattern: $ => prec(1, seq('mut?', $._pattern)),

    // Read-access binding in pattern: `Some(ref t)`, `Foo { ref x }`
    ref_pattern: $ => prec(1, seq('ref', $._pattern)),

    // Mutable value binding in pattern: `Some(var t)`, `Foo { var x }`
    var_pattern: $ => prec(1, seq('var', $._pattern)),

    tuple_pattern: $ => seq(
      '(',
      sepTrailing($._pattern, ','),
      ')',
    ),

    path_pattern: $ => prec(1, $._pattern_path),

    // A pattern's path starts as any path does, a qualified type included:
    // `<T as Trait>::Out { x }`.
    _pattern_path: $ => choice(
      // Match path_type precedence so ((a, b), _) can still reduce as a pattern.
      prec(PREC.PATH + 5, $.path),
      $.scoped_path,
      prec.left($.qualified_path_type),
    ),

    path_tuple_pattern: $ => prec(2, seq(
      $._pattern_path,
      optional(field('type_arguments', $.generic_arg_list)),
      '(',
      sepTrailing($._pattern, ','),
      ')',
    )),

    record_pattern: $ => prec(3, seq(
      $._pattern_path,
      optional(field('type_arguments', $.generic_arg_list)),
      // A quoted record can still be a pattern after the scanner has
      // marked the brace for the competing record expression.
      optional($._record_brace_before_block),
      '{',
      sepTrailing($._record_pattern_field_element, ','),
      '}',
    )),

    _record_pattern_field_element: $ => choice($.record_pattern_field, $._spread_quote_splice),

    record_pattern_field: $ => choice(
      seq(
        field('name', $._quoted_name),
        ':',
        field('pattern', $._pattern),
      ),
      // Nested patterns: record, path_tuple, or scoped path patterns
      $.record_pattern,
      $.path_tuple_pattern,
      // Scoped path in field position: e.g., `Bar::Unit` inside `Foo { x, Bar::Unit }`
      $.scoped_path,
      field('name', $._quoted_name),
      // Marked shorthand bindings: `Foo { mut x, ref y, var z }`
      $.mut_pattern,
      $.maybe_mut_pattern,
      $.ref_pattern,
      $.var_pattern,
      $.rest_pattern,
      $.wildcard_pattern,
      $.literal_pattern,
      $.tuple_pattern,
      $.or_pattern,
    ),

    or_pattern: $ => prec.left(seq(
      $._pattern,
      '|',
      $._pattern,
    )),

    // ==================== PATHS ====================

    // _path: shared between expression and type contexts
    // Used as the left side of scoped_path for recursive qualification
    _path: $ => choice(
      $._quoted_name,
      $.scoped_path,
      'self',
      'Self',
      'super',
      'ingot',
    ),

    // path: used in type/pattern/non-expression contexts (use statements, type refs, etc.)
    path: $ => prec.right(seq(
      $.path_segment,
      repeat(prec.right(PREC.PATH + 1, seq('::', $.path_segment))),
    )),

    path_segment: $ => choice(
      $._quoted_name,
      'self',
      'Self',
      'super',
      'ingot',
    ),

    // These names are keywords in kind bounds and callable trait shapes.
    // They serve as ordinary identifiers in other name positions.
    _contextual_identifier: $ => choice(
      $.identifier,
      alias(choice('Constraint', 'Fn', 'FnMut', 'FnOnce', 'kind'), $.identifier),
    ),

    // ==================== ATTRIBUTES ====================

    attribute_list: $ => repeat1(choice($.attribute, $.doc_comment)),

    attribute: $ => seq(
      '#',
      '[',
      choice($._attribute_body, seq('unsafe', '(', $._attribute_body, ')')),
      ']',
    ),

    // Attributes of the enclosing module, at the start of a file or `mod`
    // body: #![cfg(target_os = "linux")]
    inner_attribute_list: $ => repeat1($.inner_attribute),

    inner_attribute: $ => seq('#!', '[', choice(
      $._default_bounds_header,
      $._attribute_body,
      // A qualified path starting with default_bounds is an ordinary attribute.
      seq(
        field('name', alias($._qualified_default_bounds_name, $.path)),
        optional($._attribute_suffix),
      ),
    ), alias($._inner_attribute_end, ']')),

    _default_bounds_header: $ => seq(
      field('name', alias('default_bounds', $.identifier)),
      alias($._default_bounds_arg_list, $.attribute_arg_list),
    ),

    _qualified_default_bounds_name: $ => prec.right(seq(
      alias($._default_bounds_name_segment, $.path_segment),
      repeat1(prec.right(PREC.PATH + 1, seq('::', $.path_segment))),
    )),

    _default_bounds_name_segment: $ => alias('default_bounds', $.identifier),

    _default_bounds_arg_list: $ => seq(
      '(',
      sepTrailing(alias($._default_bound_arg, $.attribute_arg), ','),
      ')',
    ),

    _default_bound_arg: $ => field('key', alias($._default_bound_path, $.path)),

    _default_bound_path: $ => seq(
      alias($._default_bound_root, $.path_segment),
      repeat(seq('::', alias($._default_bound_segment, $.path_segment))),
    ),

    _default_bound_root: $ => choice($._default_bound_segment, 'ingot'),

    _default_bound_segment: $ => alias($._default_bound_identifier, $.identifier),

    _attribute_body: $ => seq(
      field('name', choice(prec(2, $.identifier), $.path)),
      optional($._attribute_suffix),
    ),

    _attribute_suffix: $ => choice(
      $.attribute_arg_list,
      // Direct key = value form: #[selector = 0x01] or #[selector = sol("...")]
      seq(choice('=', ':'), field('value', $._attribute_value)),
    ),

    attribute_arg_list: $ => seq(
      '(',
      sepTrailing($.attribute_arg, ','),
      ')',
    ),

    attribute_arg: $ => choice(
      seq(
        field('key', $.identifier),
        optional(seq(
          choice('=', ':'),
          field('value', $._attribute_value),
        )),
      ),
      // An expression argument: #[selector(0x01)], #[slot(BASE + 1)]
      prec(-1, field('value', $._expression)),
    ),

    // Attribute values: literals, identifiers, paths, or call expressions
    // e.g., `0x01`, `sol("transfer(address,uint256)")`, `std::abi::sol("...")`
    _attribute_value: $ => choice(
      $.identifier,
      $.integer_literal,
      $.string_literal,
      $.byte_literal,
      $.boolean_literal,
      // Function call in attribute: sol("...") or std::abi::sol("...")
      $.attribute_call_expression,
    ),

    attribute_call_expression: $ => prec(2, seq(
      field('function', choice(prec(3, $.identifier), $.path)),
      '(',
      sepTrailing(choice($.string_literal, $.integer_literal, $.identifier), ','),
      ')',
    )),

    visibility: $ => seq(
      'pub',
      optional(seq(
        '(',
        choice(
          'ingot',
          'super',
          seq('in', $.path),
        ),
        ')',
      )),
    ),

    // ==================== LITERALS ====================

    literal: $ => choice(
      $.integer_literal,
      $.string_literal,
      $.byte_literal,
      $.boolean_literal,
    ),

    integer_literal: $ => token(choice(
      /[0-9]+(?:_[0-9]+)*/,
      /0[bB][0-1]+(?:_[0-1]+)*/,
      /0[oO][0-7]+(?:_[0-7]+)*/,
      /0[xX][0-9a-fA-F]+(?:_[0-9a-fA-F]+)*/,
    )),

    string_literal: $ => seq(
      '"',
      repeat(choice(
        $._string_content,
        $.escape_sequence,
      )),
      '"',
    ),

    _string_content: $ => token.immediate(prec(1, /[^"\\]+/)),

    escape_sequence: $ => token.immediate(seq(
      '\\',
      /[\\"nrt]/,
    )),

    // `b'x'`: one ASCII character or an escape, a `u8`.
    byte_literal: $ => token(seq(
      "b'",
      choice(
        /[^'\\\n\r]/,
        /\\[nrt0\\'"]/,
        /\\x[0-9a-fA-F]{2}/,
      ),
      "'",
    )),

    boolean_literal: $ => choice('true', 'false'),

    // ==================== COMMENTS ====================

    // Regular comment: // but NOT ///
    // NOTE: Must NOT use prec(-1) here. Negative precedence on extras causes
    // tree-sitter to fail to match line comments in certain parser states
    // (e.g., between recv arms, after method chain suppression), resulting
    // in `//` being consumed as two `/` tokens and breaking the parse.
    line_comment: $ => token(seq('//', /[^\r\n]*/)),

    // Doc comment: /// (higher priority than line_comment)
    doc_comment: $ => token(prec(1, seq('///', /[^\n]*/))),

    block_comment: $ => seq(
      '/*',
      optional($._block_comment_content),
      $._block_comment_end,
    ),

    // ==================== IDENTIFIERS ====================

    identifier: $ => /[a-zA-Z_][a-zA-Z0-9_]*/,
  },
});

// Helper: separated by separator with optional trailing
function sepTrailing(rule, sep) {
  return optional(seq(rule, repeat(seq(sep, rule)), optional(sep)));
}

// Helper: one or more separated by separator
function sep1(rule, sep) {
  return seq(rule, repeat(seq(sep, rule)));
}
