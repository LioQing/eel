# Tree-sitter for Eel

This grammar groups tokens and delimiters for highlighting. Eel's Rust
parser handles syntax validation and operator fixity.

After editing `grammar.js` or `queries/eel/highlights.scm`, run
`node editor/tree-sitter-eel/generate.mjs` from the repository root.
Commit the generated parser and the copy of the query in `editor/zed`.

[Neovim](../nvim) reads the shared query directly. Rebuild its native
parser after changing the grammar. [Zed](../zed) compiles the parser
from Git.
