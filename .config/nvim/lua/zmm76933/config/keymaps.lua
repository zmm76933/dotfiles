local keymap = vim.keymap
local opts = { noremap = true, silent = true }

-- Emacs keybindings
keymap.set("i", "<C-f>", "<right>")
keymap.set("i", "<C-b>", "<left>")

-- Select all
keymap.set("n", "<C-a>", "gg<S-v>G")

-- Save with root permission (not working for now)
vim.api.nvim_create_user_command("W", "w !sudo tee > /dev/null %", {})

-- Disable continuations
keymap.set("n", "<Leader>o", "o<Esc>^Da", opts)
keymap.set("n", "<Leader>O", "O<Esc>^Da", opts)

-- Toggle inlay hints
keymap.set("n", "<leader>i", function()
  -- require("zmm76933.lsp").toggleInlayHints()
end)

-- Yank current file path
keymap.set("n", "<leader>yf", function()
  require("zmm76933.utils.editor").yank_relative_path_with_line()
end, { desc = "Yank relative path with line number" })

keymap.set("n", "<leader>yp", function()
  require("zmm76933.utils.editor").yank_absolute_path_with_line()
end, { desc = "Yank absolute path with line number" })

keymap.set("v", "<leader>cc", ":<C-u>lua require('zmm76933.utils.editor').copy_as_codeblock()<CR>")

keymap.set("n", "<leader>j", function()
  require("zmm76933.utils.editor").open_package_json()
end, { desc = "Open package.json in floating window" })

keymap.set("n", "<leader>bd", function()
  require("zmm76933.utils.editor").delete_hidden_buffers()
end, { desc = "Delete hidden buffers" })
