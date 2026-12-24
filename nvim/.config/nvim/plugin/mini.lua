vim.pack.add({ 'https://github.com/nvim-mini/mini.nvim' })

require('mini.pairs').setup()

require('mini.indentscope').setup()

require('mini.statusline').setup({
  use_icons = true,
  set_vim_settings = true,
})

require('mini.starter').setup({
  -- figlet -f small theovim
  header = [[
              \/   \/
              |\__/,|     _
            _.|o o  |_   ) )
          -(((---(((--------
              [ Oliver ]
      _   _                _
    | |_| |_  ___ _____ _(_)_ __
    |  _| ' \/ -_) _ \ V / | '  \
     \__|_||_\___\___/\_/|_|_|_|_|
  ]],
})

local miniclue = require('mini.clue')
miniclue.setup({
  triggers = {
    -- leader
    { mode = 'n', keys = '<Leader>' },
    { mode = 'x', keys = '<Leader>' },
    -- square brackets
    { mode = 'n', keys = ']' },
    { mode = 'n', keys = '[' },
    -- builtin completion
    { mode = 'i', keys = '<C-x>' },
    -- g
    { mode = 'n', keys = 'g' },
    { mode = 'x', keys = 'g' },
    -- marks
    { mode = 'n', keys = "'" },
    { mode = 'x', keys = "'" },
    { mode = 'n', keys = '`' },
    { mode = 'x', keys = '`' },
    -- registers
    { mode = 'n', keys = '"' },
    { mode = 'x', keys = '"' },
    { mode = 'i', keys = '<C-r>' },
    -- window commands
    { mode = 'n', keys = '<C-w>' },
    -- z
    { mode = 'n', keys = 'z' },
    { mode = 'x', keys = 'z' },
  },

  clues = {
    miniclue.gen_clues.square_brackets(),
    miniclue.gen_clues.builtin_completion(),
    miniclue.gen_clues.g(),
    miniclue.gen_clues.marks(),
    miniclue.gen_clues.registers(),
    miniclue.gen_clues.windows(),
    miniclue.gen_clues.z(),
  },

  window = {
    delay = 300,
    config = {
      width = 'auto',
      border = 'rounded',
    },
  },
})
