if true then return {} end -- WARN: REMOVE THIS LINE TO ACTIVATE THIS FILE

-- Customize None-ls sources (Prettier and other formatters/linters are configured by AstroCommunity packs)

---@type LazySpec
return {
  "nvimtools/none-ls.nvim",
  opts = function(_, opts)
    -- opts.sources = require("astrocore").list_insert_unique(opts.sources, {})
  end,
}
