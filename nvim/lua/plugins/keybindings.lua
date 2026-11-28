-- Spacemacs-style `fd` escape chord via better-escape.nvim (avoids insert-mode lag on `f`)

---@type LazySpec
return {
  "max397574/better-escape.nvim",
  opts = {
    mappings = {
      i = { f = { d = "<Esc>" } },
      v = { f = { d = "<Esc>" } },
      c = { f = { d = "<Esc>" } },
    },
  },
}
