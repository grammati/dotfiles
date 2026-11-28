-- Customize Treesitter
-- --------------------
-- In AstroNvim v7, treesitter is configured through AstroCore
-- (nvim-treesitter `main` manages parser downloads and Neovim 0.12 handles highlighting).

---@type LazySpec
return {
  "AstroNvim/astrocore",
  ---@type AstroCoreOpts
  opts = {
    treesitter = {
      highlight = true,
      indent = true,
      auto_install = true,
      ensure_installed = {
        "diff",
        "git_config",
        "git_rebase",
        "gitcommit",
        "gitignore",
        "query",
        "regex",
        "sql",
        "vim",
        "vimdoc",
      },
    },
  },
}
