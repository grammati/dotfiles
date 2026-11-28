-- Customize Mason
--
-- Language servers, formatters, linters, and debuggers are installed automatically
-- by the AstroCommunity packs imported in `lua/community.lua`.
-- Only add standalone tools here that aren't pulled in by a pack.

---@type LazySpec
return {
  {
    "WhoIsSethDaniel/mason-tool-installer.nvim",
    opts = {
      ensure_installed = {
        -- Required by nvim-treesitter `main` (>= 0.26.1) to compile parsers
        "tree-sitter-cli",
      },
    },
  },
}
