; Edit editor/tree-sitter-eel/queries/eel/highlights.scm and run generate.mjs.
(comment) @comment
(keyword) @keyword
(boolean) @boolean
(unit) @constant.builtin
(wildcard) @variable.special
(number) @number
[(character) (string) (text)] @string
(interpolated_string "\"" @string)
[(escape) (escaped_brace)] @string.escape
(format) @constant
[(operator) "=" "#" "." ".."] @operator
["," ";"] @punctuation.delimiter
["(" ")" "[" "]" "{" "}"] @punctuation.bracket
(interpolation ["{" "}"] @punctuation.special)

(identifier) @variable
((identifier) @keyword . (braces) (#eq? @keyword "mod"))
("#" . (identifier) @type)
((identifier) @type . "=" . "#")
((identifier) @function . "=" . (keyword) @_fn (#eq? @_fn "fn"))
((identifier) @function . (parentheses))
(interpolated_string (identifier) @function)
