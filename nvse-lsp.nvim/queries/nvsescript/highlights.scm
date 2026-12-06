; The groups are the ones Neovim gives the semantic tokens of the server, so
; a hover has the colors of the script it is about.

(comment) @comment
(string) @string
(escape) @string.escape
(number) @number
(boolean) @boolean
(null) @constant.builtin
(type) @type
(keyword) @keyword
(identifier) @variable
(call
  function: (identifier) @function)
(operator) @operator

[
  "("
  ")"
  "["
  "]"
  "{"
  "}"
  "->"
  ";"
] @punctuation

; After the braces above, which the last one of these also is.
(interpolation
  [
    "${"
    "}"
  ] @string.escape)
