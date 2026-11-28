-- Work around uv's ~/.local/bin/python3 symlink breaking `python3 -m venv`
-- (which Mason uses for PyPI packages like basedpyright and debugpy).
local py3 = vim.fn.exepath "python3"
if py3 ~= "" then
  local real = (vim.uv or vim.loop).fs_realpath(py3)
  if real and real:find("/uv/python/", 1, true) then
    local real_bin = vim.fn.fnamemodify(real, ":h")
    if vim.fn.executable(real_bin .. "/python3") == 1 and not vim.env.PATH:find(real_bin, 1, true) then
      vim.env.PATH = real_bin .. ":" .. vim.env.PATH
    end
  end
end

-- This file simply bootstraps the installation of Lazy.nvim and then calls other files for execution
-- This file doesn't necessarily need to be touched, BE CAUTIOUS editing this file and proceed at your own risk.
local lazypath = vim.env.LAZY or vim.fn.stdpath "data" .. "/lazy/lazy.nvim"

if not (vim.env.LAZY or (vim.uv or vim.loop).fs_stat(lazypath)) then
  -- stylua: ignore
  local result = vim.fn.system({ "git", "clone", "--filter=blob:none", "https://github.com/folke/lazy.nvim.git", "--branch=stable", lazypath })
  if vim.v.shell_error ~= 0 then
    -- stylua: ignore
    vim.api.nvim_echo({ { ("Error cloning lazy.nvim:\n%s\n"):format(result), "ErrorMsg" }, { "Press any key to exit...", "MoreMsg" } }, true, {})
    vim.fn.getchar()
    vim.cmd.quit()
  end
end

vim.opt.rtp:prepend(lazypath)

-- validate that lazy is available
if not pcall(require, "lazy") then
  -- stylua: ignore
  vim.api.nvim_echo({ { ("Unable to load lazy from: %s\n"):format(lazypath), "ErrorMsg" }, { "Press any key to exit...", "MoreMsg" } }, true, {})
  vim.fn.getchar()
  vim.cmd.quit()
end

require "lazy_setup"
require "polish"
