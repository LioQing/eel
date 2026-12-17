vim.bo.commentstring = "// %s"
vim.treesitter.start()
vim.b.undo_ftplugin = "setlocal commentstring< | lua vim.treesitter.stop()"
