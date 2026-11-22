if vim.loader then
  vim.loader.enable()
end

-- _G.dd = function(...)
--     require("util.debug").dump(...)
-- end
-- vim.print = _G.dd

_G.zmm76933 = require("zmm76933.utils")
require("zmm76933.config.options")
require("zmm76933.config.keymaps")
require("zmm76933.config.autocmds")
require("zmm76933.config.commands")
require("zmm76933.config.workarounds")
require("zmm76933.plugins")
