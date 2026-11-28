-- AstroLSP allows you to customize the features in AstroNvim's LSP configuration engine
-- Configuration documentation can be found with `:h astrolsp`

---@type LazySpec
return {
  "AstroNvim/astrolsp",
  ---@type AstroLSPOpts
  opts = {
    formatting = {
      -- Format manually with <Leader>lf instead of auto-formatting on every save
      format_on_save = {
        enabled = false,
      },
      -- Let Prettier (prettierd) format JS/TS and StyLua format Lua
      disabled = {
        "vtsls",
        "lua_ls",
      },
      timeout_ms = 1000,
    },
    config = {
      -- kotlin-language-server fails with Gson JsonSyntaxException if init_options is `{}`
      -- (empty Lua tables encode as JSON `[]` instead of `{}`).
      kotlin_language_server = {
        init_options = {
          storagePath = vim.fs.joinpath(vim.fn.stdpath "cache", "kotlin_language_server"),
        },
      },
    },
  },
}
