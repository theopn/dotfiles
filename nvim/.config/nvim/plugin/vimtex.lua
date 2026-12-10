-- Settings come before vimtex loads
vim.g.vimtex_view_method = "skim"     --> macOS
-- vim.g.vimtex_view_method = "zathura" --> Linux

-- Add -shell-escape when external tools are needed
-- (e.g. minted, which requires pygmentize)
vim.g.vimtex_compiler_latexmk = {
  options = {
    "-shell-escape",
    "-verbose",
    "-file-line-error",
    "-synctex=1",
    "-interaction=nonstopmode",
  },
}

-- Vimtex does not like filetype autocmd (lazyloading)
vim.pack.add({ "https://github.com/lervag/vimtex" })
