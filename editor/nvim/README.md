# Eel for Neovim

Requires Neovim 0.10 or newer, a C compiler, and Node.js with npm for
the build. No plugin manager or language server is required.

From `editor/tree-sitter-eel`, build the native parser:

```sh
npx -y tree-sitter-cli@0.25.10 generate --abi 14
npx -y tree-sitter-cli@0.25.10 build -o ../nvim/parser/eel.so
```

Use the `.so` filename on Windows too. Add the following to `init.lua`,
adjusting the path to your checkout:

```lua
vim.opt.runtimepath:prepend("/path/to/eel/editor/nvim")
```

Restart Neovim and open a `.eel` file. Use `:Inspect` on a keyword to
check the highlight captures.
