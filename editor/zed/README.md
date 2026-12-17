# Eel for Zed

Clone the Eel repository. In Zed, run `zed: install dev extension` from
the command palette and select `editor/zed`. Open a `.eel` file to use it.

Zed fetches the parser from `master` on GitHub. To test a local grammar
change, set `repository` under `[grammars.eel]` to a `file:///` URL for
the repository root and `rev` to the local commit containing the parser.

The [grammar and highlighting queries](../tree-sitter-eel) are shared with Neovim.
