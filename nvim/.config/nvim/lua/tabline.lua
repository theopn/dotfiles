--- *tabline.lua* Theovim Tabline
--- $ figlet -f tinker-joy theovim
---  o  o
---  |  |                  o
--- -o- O--o o-o o-o o   o   o-O-o
---  |  |  | |-' | |  \ /  | | | |
---  o  o  o o-o o-o   o   | o o o
---
--- Initialize tabline with:
--- - Clickable tab list
--- - Number of window iff there is more than one
--- - List of buffers in the current tab

Tabline = {}

-- md-alpha
local logo = " Theo "
local window_icon = ""
local sep_spike = ""
local sep_round_l = ""
local sep_round_r = ""
local close_btn = ""

if not vim.g.have_nerd_font then
  logo = " <Theovim> "
  window_icon = "WINS:"
  sep_spike = ""
  sep_round_l = ""
  sep_round_r = ""
  close_btn = "X"
end


---Given a list of |window-ID|, filters out abnormal (i.e., float) windows.
---The mechanism relies on checking the `relative` field of the window config (|api-win_config|),
---as |api-floatwin| states "To check whether a window is floating, check whether `relative` option ... is non-empty."
---Example:
---
---```lua
---local currTabNonFloats = filterFloatWins(vim.api.nvim_tabpage_list_wins(0))
---```
---@param winids table List of window-iD
---@return table nonFloats List of window-ID of non-floating windows
local function filterFloatWins(winids)
  local nonFloats = {}
  for _, winid in pairs(winids) do
    if vim.api.nvim_win_get_config(winid).relative == "" then
      nonFloats[#nonFloats + 1] = winid
    end
  end
  return nonFloats
end


---Format a string for Vim tabline based on tabs and buffers on the current tab
---@return string s Formatted string to be used as a Vim tabline
Tabline.build = function()
  local s = "%#MiniTablineCurrent#" .. logo .. "%#MiniTablineCurrentSep#" .. sep_spike
  s = s .. "%<" --> Truncation starts after the logo

  -- ========== Left ==========
  -- List of tabs
  -- ==========================

  local currTabID = vim.api.nvim_get_current_tabpage()
  for _, tabID in pairs(vim.api.nvim_list_tabpages()) do
    -- This should not happen
    if not vim.api.nvim_tabpage_is_valid(tabID) then break end

    local tabNum = vim.api.nvim_tabpage_get_number(tabID)
    local winids = filterFloatWins(vim.api.nvim_tabpage_list_wins(tabID))

    -- Basic setup

    -- hl for active and inactive tab
    local hl = (tabID == currTabID) and "TabLineSel" or "TabLine"
    local edge_hl = "%#" .. hl .. "Sep#" --> highlight group for separator glyphs

    s = s .. "%" .. tabNum .. "T"        --> make tab clickable (%nT)
    s = s .. edge_hl .. sep_round_l      --> separator

    s = s .. "%#" .. hl .. "#"
    s = s .. tabNum .. " " --> Tab index

    -- Add a number of windows in the tab, if more than one windows
    if #winids > 1 then
      s = s .. "[" .. window_icon .. " " .. (#winids) .. "]"
    end

    -- Make close button clickable ("%nX", %999X closes the current tab)
    s = s .. "%" .. tabNum .. "X"
    s = s .. close_btn

    -- Add a reset button (%T)
    s = s .. "%T"
    -- Add a BG highlight and left spacing
    s = s .. edge_hl .. sep_round_r .. " %#TabLineFill#"
  end

  -- ========== Middle ==========
  -- Empty space
  -- ============================
  s = s .. "%="            --> spacer
  s = s .. "%#TabLineSel#" --> highlight

  return s
end


-- Set tabline. The Lua function called must be globally accessible
Tabline.setup = function()
  -- Create highlight groups "<insert name>Sep" that fills the gap in separator glyphs
  local augroup = vim.api.nvim_create_augroup("TheovimTabline", { clear = true })
  vim.api.nvim_create_autocmd("ColorScheme", {
    group = augroup,
    callback = function()
      -- fg = background of the group (so that the glyph looks like it's an extension oof the BG)
      -- bg = rest of the tabline color to give an empty space (tabby.nvim calls it "fill")
      local get = vim.api.nvim_get_hl
      local bg = get(0, { name = "TabLineFill", link = false }).bg
      for _, name in ipairs({ "MiniTablineCurrent", "TabLineSel", "TabLine" }) do
        local fg = get(0, { name = name, link = false }).bg
        vim.api.nvim_set_hl(0, name .. "Sep", { fg = fg, bg = bg })
      end
    end,
  })
  vim.api.nvim_exec_autocmds("ColorScheme", { group = augroup }) --> run once in the init

  vim.go.tabline = "%!v:lua.Tabline.build()"
end

return Tabline
