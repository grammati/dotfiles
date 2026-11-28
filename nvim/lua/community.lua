-- AstroCommunity: import any community modules here
-- We import this file in `lua/lazy_setup.lua` before the `plugins/` folder.
-- This guarantees that the specs are processed before any user plugins.
--
-- Browse all available packs at https://github.com/AstroNvim/astrocommunity

---@type LazySpec
return {
  "AstroNvim/astrocommunity",

  -- Lua: lua_ls, stylua, and treesitter for editing this Neovim config itself
  { import = "astrocommunity.pack.lua" },

  -- TypeScript / JavaScript: vtsls language server, treesitter, js-debug-adapter, package-info
  { import = "astrocommunity.pack.typescript" },

  -- Prettier formatting (prettierd) for JS/TS/JSON/YAML/Markdown/CSS/HTML
  { import = "astrocommunity.pack.prettier" },

  -- Python: basedpyright (navigation, hover, type checking) + ruff (linting & formatting)
  { import = "astrocommunity.pack.python.base" },
  { import = "astrocommunity.pack.python.basedpyright" },
  { import = "astrocommunity.pack.python.ruff" },

  -- Config & Docs
  { import = "astrocommunity.pack.json" },
  { import = "astrocommunity.pack.yaml" },
  { import = "astrocommunity.pack.toml" },
  { import = "astrocommunity.pack.markdown" },
  { import = "astrocommunity.pack.bash" },
  { import = "astrocommunity.pack.docker" },

  -- Kotlin
  { import = "astrocommunity.pack.kotlin" },
}
