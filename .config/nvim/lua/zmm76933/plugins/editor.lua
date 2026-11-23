-- Completion
---@module 'blink.cmp'
---@type blink.cmp.Config
require("blink.cmp").setup({
  snippets = {
    preset = "default",
  },
  completion = {
    accept = {
      -- experimental auto-brackets support
      auto_brackets = {
        enabled = true,
      },
    },
    menu = {
      border = "none",
      draw = {
        treesitter = { "lsp" },
      },
    },
    documentation = {
      auto_show = true,
      auto_show_delay_ms = 200,
    },
    ghost_text = {
      -- TODO: Specify AI completion
      enabled = vim.g.ai_cmp,
    },
  },

  -- sources = {
  --   -- adding any nvim-cmp sources here will enable them
  --   -- with blink.compat
  --   compat = {},
  --   default = { "lsp", "path", "snippets", "buffer" },
  -- },

  cmdline = {
    enabled = true,
    keymap = {
      preset = "cmdline",
      ["<Right>"] = false,
      ["<Left>"] = false,
    },
    completion = {
      list = { selection = { preselect = false } },
      menu = {
        auto_show = function(ctx)
          return vim.fn.getcmdtype() == ":"
        end,
      },
      ghost_text = { enabled = true },
    },
  },

  keymap = {
    preset = "enter",
    ["<C-y>"] = { "select_and_accept" },
    ["<C-u>"] = { "scroll_documentation_up", "fallback" },
    ["<C-d>"] = { "scroll_documentation_down", "fallback" },
    ["<Tab>"] = {
      function(cmp)
        if cmp.snippet_active() then
          return cmp.snippet_forward()
        else
          return cmp.select_and_accept()
        end
      end,
      "fallback",
    },
    ["<S-Tab>"] = { "snippet_backward", "fallback" },
  },

  appearance = {
    kind_icons = zmm76933.icons.kinds,
  },
})

require("mini.pairs").setup({
  modes = { insert = true, command = true, terminal = false },
})

require("mini.diff").setup({
  view = {
    -- show whole reference part above whole buffer part, as in `git diff`
    overlay_style = "hunk",
  },
  mappings = {
    -- same keymaps as codediff.nvim
    goto_next = "]c",
    goto_prev = "[c",
  },
})
-- Comments
require("todo-comments").setup()

-- Git integration
require("gitsigns").setup()
require("gitlinker").setup()

-- Formatting
local oxfmtFormatter = { "oxfmt", "prettierd", "prettier", stop_after_first = true }
require("conform").setup({
  default_format_opts = {
    timeout_ms = 3000,
    async = false,
    quiet = false,
    lsp_format = "fallback",
  },
  formatters_by_ft = {
    javascript = oxfmtFormatter,
    typescript = oxfmtFormatter,
    javascriptreact = oxfmtFormatter,
    typescriptreact = oxfmtFormatter,
    json = oxfmtFormatter,
    css = oxfmtFormatter,
    html = oxfmtFormatter,
    markdown = oxfmtFormatter,
    yaml = oxfmtFormatter,
    less = oxfmtFormatter,
    scss = oxfmtFormatter,
    ["markdown.mdx"] = oxfmtFormatter,
    sh = { "shfmt" },
    fish = { "fish_indent" },
  },
  formatters = {
    oxfmt = {
      -- Treat oxfmt as available only when the project has an oxfmt config
      -- (.oxfmtrc.json / .oxfmtrc.jsonc). Without it, oxfmt is skipped and the
      -- formatter list falls back to prettier.
      require_cwd = true,
    },
  },
  format_on_save = function(bufnr)
    if vim.b[bufnr].disable_autoformat then
      return
    end
    return {
      timeout_ms = 500,
      lsp_fallback = true,
    }
  end,
})

-- Input method
require("im_select").setup({
  -- IM will be set to `default_im_select` in `normal` mode
  -- For Windows/WSL, default: "1033", aka: English US Keyboard
  -- For macOS, default: "com.apple.keylayout.ABC", aka: US
  -- For Linux, default:
  --               "keyboard-us" for Fcitx5
  --               "1" for Fcitx
  --               "xkb:us::eng" for ibus
  -- You can use `im-select` or `fcitx5-remote -n` to get the IM's name
  default_im_select = "net.mtgto.inputmethod.macSKK.ascii",

  -- Can be binary's name, binary's full path, or a table, e.g. 'im-select',
  -- '/usr/local/bin/im-select' for binary without extra arguments,
  -- or { "AIMSwitcher.exe", "--imm" } for binary need extra arguments to work.
  -- For Windows/WSL, default: "im-select.exe"
  -- For macOS, default: "macism"
  -- For Linux, default: "fcitx5-remote" or "fcitx-remote" or "ibus"
  default_command = "macism",

  -- Restore the default input method state when the following events are triggered
  set_default_events = { "VimEnter", "FocusGained", "InsertLeave", "CmdlineLeave" },

  -- Restore the previous used input method state when the following events
  -- are triggered, if you don't want to restore previous used im in Insert mode,
  -- e.g. deprecated `disable_auto_restore = 1`, just let it empty
  -- as `set_previous_events = {}`
  set_previous_events = {},

  -- Show notification about how to install executable binary when binary is missing
  keep_quiet_on_no_binary = false,

  -- Async run `default_command` to switch IM or not
  async_switch_im = true,
})

-- Colors
vim.lsp.document_color.enable(false)
require("nvim-highlight-colors").setup({
  render = "background",
  enable_hex = true,
  enable_short_hex = true,
  enable_rgb = true,
  enable_hsl = true,
  enable_hsl_without_function = true,
  enable_ansi = true,
  enable_var_usage = true,
  enable_tailwind = false,
})
