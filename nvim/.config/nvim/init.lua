--- init.lua
---
---      \/       \/
---      /\_______/\
---     /   o   o   \
---    (  ==  ^  ==  )
---     )  [Ollie]  (
---    (             )
---    ( (  )   (  ) )
---   (__(__)___(__)__)
---  ___
---   | |_  _  _     o __
---   | | |(/_(_)\_/ | |||
---  Oliver : https://www.asciiart.eu/animals/cats + Jonathan added a few layers of belly because Oliver is a chunky boi
---
--- Global variable initialization and module calls

-- Global variables
vim.g.have_nerd_font = true
vim.g.have_transparent_bg = true
if vim.g.neovide then
  require("neovide")
end

-- Opt in for the experimental UI feature (see |ui2|)
require("vim._core.ui2").enable({})

-- Core modules
require("opt")
require("keymaps")
require("commands")
require("autocmds")
require("lsp")

vim.schedule(function()
  require("tabline").setup()
  require("winbar").setup()
end)

