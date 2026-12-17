local editor = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h:h")
vim.opt.runtimepath:append(editor .. "/tree-sitter-eel")
vim.filetype.add({ extension = { eel = "eel" } })
