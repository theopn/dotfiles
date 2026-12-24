local border = 'rounded'
local winblend = 0

vim.pack.add({
  'https://github.com/saghen/blink.lib',
  'https://github.com/saghen/blink.cmp',
  'https://github.com/rafamadriz/friendly-snippets',
})

local cmp = require('blink.cmp')
-- build the fuzzy matcher (no-op when a library for the current commit exists)
cmp.build():pwait()

---@module 'blink.cmp'
---@type blink.cmp.Config
local opts = {
  -- enter preset gives: (https://cmp.saghen.dev/configuration/keymap.html)
  -- C-Spc: trigger
  -- C-e: cancel
  -- C-y: accept
  -- C-n/C-p up/down
  -- C-b/C-f: scroll doc
  -- C-k signature help
  keymap = {
    preset = 'enter',

    -- how does no preset provides a good tab completion??
    ['<Tab>'] = { 'snippet_forward', 'select_next', 'fallback' },
    ['<S-Tab>'] = { 'snippet_backward', 'select_prev', 'fallback' },
  },

  completion = {
    -- key|wrd searches "keywrd" instead of just "key" ("prefix")
    keyword = { range = 'full' },
    list = {
      selection = {
        -- do not preselect first item
        preselect = false,
        -- insert selected item, C-e to discard
        auto_insert = true,
      },
    },

    menu = {
      border = border,
      winblend = winblend,
      draw = {
        -- nvim-cmp like
        columns = { { 'label', 'label_description', gap = 1 }, { 'kind_icon', 'kind' } },
        padding = 1,
      },
    },

    documentation = {
      auto_show = true,
      auto_show_delay_ms = 50,
      window = {
        border = border,
        winblend = winblend,
      },
    },
  },

  signature = {
    enabled = true,
    window = {
      border = border,
      winblend = winblend,
    },
  },

  sources = {
    default = { 'lsp', 'buffer', 'snippets', 'path' },
    -- friendly_snippets is enabled by default in the snippets source
  },

  appearance = { nerd_font_variant = 'mono' },

  cmdline = { enabled = true },

  fuzzy = { implementation = 'rust' },
}

cmp.setup(opts)
