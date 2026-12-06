// The tokens of an NVSE script, and little of how they go together: the same
// as `vscode/syntaxes/nvsescript.json` knows. Neovim colors a block of code in
// markdown by the parser of its language, and the server writes a hover as
// such a block. A hover is a type and not a script, so a grammar of scripts
// would be of no use there, while any text is a sequence of tokens.
//
// The tokens are the ones of `src/lexer.rs`, except the names of the block
// types, which are plain names here. A few of them are what they are by
// where they are, and that is all there is of the parser here.
//
// `make generate-parser` writes `src/parser.c` from this file.

// One token for all of the words, which the lexer reads in any case.
const words = (...words) => token(choice(...words.map(x => new RegExp(x, "i"))));

// What goes on with a name that starts with a digit.
const WORD = /[0-9A-Za-z_]*/;

// What a string has after its quote or one of its parts: another part and the
// `rest` after that one, or one of its `ends`. An interpolation is not after
// a backslash, where `${` is text, and that backslash is an escaped one: `\$`
// is no escape.
const string_rest = ($, rest, after_backslash, ...ends) => choice(
  seq(choice($._string_text, $.escape, $.interpolation), rest),
  seq(alias($._backslash, $.escape), after_backslash),
  ...ends,
);
const string_after_backslash = ($, rest, after_backslash, ...ends) => choice(
  seq(choice($._string_text, $.escape), rest),
  seq(alias($._backslash, $.escape), after_backslash),
  ...ends,
);

module.exports = grammar({
  name: "nvsescript",

  extras: _ => [/\s/],
  word: $ => $.identifier,

  rules: {
    // A `}` that closes nothing is one all the same.
    source: $ => repeat(choice($._token, $.string, $._number_sign, $.braces, "}")),

    _token: $ => choice(
      $.comment,
      $.number,
      $.boolean,
      $.null,
      $.type,
      $.keyword,
      $.call,
      $._number_name,
      $.identifier,
      $.operator,
      "(", ")", "[", "]", "->", ";", ",", ".", "_",
    ),

    // What is in braces, which the end of the text closes as well.
    _nested: $ => choice($._token, $.string, alias("#", $.operator), $.braces),
    braces: $ => prec.right(seq("{", repeat($._nested), optional("}"))),

    // A block comment that nothing closes ends with the text.
    comment: _ => token(choice(
      /\/\/[^\r\n]*/,
      /\/\*[^*]*\*+([^/*][^*]*\*+)*\//,
      /\/\*([^*]|\*+[^*/])*\**/,
    )),

    // A string ends with its quote, or with its line and the text. What is
    // in it is not skipped as whitespace, and wins over it.
    string: $ => choice($._closed_string, $._cut_string),

    _closed_string: $ => seq('"', $._closed_rest),
    _closed_rest: $ => string_rest($, $._closed_rest, $._closed_after_backslash, '"'),
    _closed_after_backslash: $ => string_after_backslash(
      $, $._closed_rest, $._closed_after_backslash, '"',
    ),

    // The line ends the string in its text, or in an interpolation, which
    // is the last of the string then.
    _cut_string: $ => prec.right(seq('"', optional($._cut_rest))),
    _cut_rest: $ => prec.right(string_rest(
      $, optional($._cut_rest), optional($._cut_after_backslash),
      $._line_end, prec(-1, alias($._cut_interpolation, $.interpolation)),
    )),
    _cut_after_backslash: $ => prec.right(string_after_backslash(
      $, optional($._cut_rest), optional($._cut_after_backslash), $._line_end,
    )),

    _string_text: _ => token.immediate(prec(1, /[^"\\$\r\n]+|\$/)),
    _line_end: _ => token.immediate(prec(1, /[\r\n]/)),
    // Any character after a backslash: only `\\`, `\n` and `\"` are escapes,
    // and the lexer reads the other ones as it reads these.
    escape: _ => token.immediate(prec(1, /\\[^\\\r\n]?/)),
    _backslash: _ => token.immediate(prec(1, /\\\\/)),

    // The code of `"${...}"` ends at the brace that pairs with the first one.
    // It is on the line of its string: a string in it is closed, and so are
    // the braces.
    interpolation: $ => seq(token.immediate(prec(1, "${")), optional($._inlines), "}"),
    _inlines: $ => repeat1(choice(
      $._token,
      alias("#", $.operator),
      alias($._closed_string, $.string),
      alias($._inline_braces, $.braces),
    )),
    _inline_braces: $ => seq("{", optional($._inlines), "}"),

    // Or the line ends it, and all that it is in with it. That is where the
    // code is, or in the last of what the code has open.
    _cut_interpolation: $ => prec.right(seq(
      token.immediate(prec(1, "${")),
      optional($._inlines),
      optional($._cut),
    )),
    _cut_braces: $ => prec.right(seq("{", optional($._inlines), optional($._cut))),
    _cut: $ => choice(
      $._code_line_end,
      alias($._cut_string, $.string),
      alias($._cut_braces, $.braces),
    ),
    // Over the whitespace that it is, which is skipped where no string is.
    _code_line_end: _ => token(prec(1, /[\r\n]/)),

    // The letters that are hex digits are part of a number in any base, so
    // `1e5` and `0b1a` are numbers. A dot is for a decimal number only.
    number: $ => choice($._integer, $._decimal),
    _integer: _ => token(choice(
      /\d([0-9ac-fA-F][0-9a-fA-F]*)?/,
      /\db[01a-fA-F]*/,
      /\dx[0-9a-fA-F]*/,
    )),
    _decimal: _ => /\d([0-9ac-fA-F][0-9a-fA-F]*)?\.\d[0-9a-fA-F]*/,

    // A `.` right after the digits that is no part of the number makes a
    // name of them: `3D.x` is the `x` of `3D`.
    _number_name: $ => seq(alias($._integer, $.identifier), token.immediate(prec(1, "."))),

    boolean: _ => words("true", "false"),
    null: _ => /null/i,
    type: _ => words("int", "bool", "double", "float", "ref", "string", "array"),
    keyword: _ => words(
      "if", "else", "while", "match", "fn", "return", "for", "in", "not", "name", "continue",
      "break",
    ),

    // `version` is a keyword after a `#` that is in no braces, where it is
    // an item of a script. In an expression the `#` is an operator, and
    // `version` a name as in any other place.
    _number_sign: $ => seq(alias("#", $.operator), optional(alias($._version, $.keyword))),
    _version: _ => /version/i,

    // A name before a parenthesis is a function that is called.
    call: $ => prec(1, seq(field("function", $.identifier), "(")),

    // A name has a letter after the underscores that it starts with: any
    // other `_` is a token. It starts with a digit when a number goes on
    // with what is no digit of its base, as in `3dNpc`, `0b12` and `0xg`.
    identifier: _ => token(choice(
      /_*\p{Alphabetic}[\p{Alphabetic}\p{N}_]*/,
      seq(/\d([g-wyzG-Z]|[0-9ac-fA-F][0-9a-fA-F]*[g-zG-Z])/, WORD),
      seq(/\db[01a-fA-F]*[2-9g-zG-Z]/, WORD),
      seq(/\dx[0-9a-fA-F]*[g-zG-Z]/, WORD),
    )),

    operator: _ => token(choice(
      "+", "-", "*", "&", "++", "--", "$", "!", "~", "+=", "-=", "*=", "/", "/=", "%", "%=", "^",
      "^=", "|=", "&=", "=", "==", "<", ">", "<=", ">=", "!=", "||", "&&", "<<", ">>", "|", ":",
      "::", "?",
    )),
  },
});
