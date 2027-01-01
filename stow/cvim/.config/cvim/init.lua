-- Options

vim.o.relativenumber = true
vim.o.number = true

vim.o.hlsearch = false
vim.o.ignorecase = true
vim.o.smartcase = true

vim.o.clipboard = "unnamedplus"

vim.o.expandtab = true
vim.o.shiftwidth = 2

vim.o.cursorline = true

-- vim.o.ttimeoutlen = 0
-- vim.o.timeoutlen = 0

vim.o.foldlevel = 1000

vim.o.wrap = false

vim.o.smartindent = true

vim.o.splitbelow = true
vim.o.splitright = true

vim.undofile = true
vim.undolevels = 10000

vim.o.foldmethod = "expr"
-- Default to treesitter folding
vim.o.foldexpr = vim.treesitter.foldexpr
-- Prefer LSP folding if client supports it
vim.api.nvim_create_autocmd("LspAttach", {
  callback = function(ev)
    local client = vim.lsp.get_client_by_id(ev.data.client_id)
    if client:supports_method("textDocument/foldingRange") then
      local win = vim.api.nvim_get_current_win()
      vim.wo[win][0].foldexpr = vim.lsp.foldexpr
    end
  end,
})

-- Make sure to setup `mapleader` and `maplocalleader` before
-- loading lazy.nvim so that mappings are correct.
vim.g.mapleader = " "
vim.g.maplocalleader = "\\"

-- Keymaps

vim.keymap.set("n", "gh", vim.lsp.buf.hover, { desc = "Show LSP hover info" })
vim.keymap.set("n", "<leader>=", vim.lsp.buf.format, { desc = "Format file with LSP" })

vim.keymap.set("n", "<leader>bd", "<CMD>:bdelete<CR>", { silent = true, desc = "Delete buffer" })

vim.keymap.set("n", "H", "<CMD>:bprevious<CR>", { silent = true, desc = "Previous buffer" })
vim.keymap.set("n", "L", "<CMD>:bnext<CR>", { silent = true, desc = "Next buffer" })

vim.keymap.set("n", "<C-h>", "<C-w>h", { silent = true })
vim.keymap.set("n", "<C-j>", "<C-w>j", { silent = true })
vim.keymap.set("n", "<C-k>", "<C-w>k", { silent = true })
vim.keymap.set("n", "<C-l>", "<C-w>l", { silent = true })

vim.keymap.set(
  "n",
  "<leader><C-L>",
  [[<Cmd>nohlsearch|diffupdate|call nvim_buf_clear_namespace(0, nvim_create_namespace("nvim.multicursor"), 0, -1)|normal! <C-L><CR>]],
  { silent = true, desc = "Clear multicursor" }
)

-- Autocmds

vim.cmd([[autocmd TextYankPost * lua vim.hl.hl_op({on_visual = false})]])

-- Help

function MoveSplitWindowSensibly(win)
  local win = win or 0

  local config = vim.api.nvim_win_get_config(win)
  if config.width / 2 > 80 then
    vim.cmd.wincmd("L")
  end
end

function ExitSensibly()
  if #vim.api.nvim_tabpage_list_wins(0) > 1 then
    vim.cmd.close()
  else
    vim.cmd.bdelete()
  end
end

vim.api.nvim_create_autocmd("FileType", {
  pattern = "help",
  callback = function(event)
    vim.api.nvim_create_autocmd("BufWinEnter", {
      buffer = event.buf,
      callback = function(event)
        MoveSplitWindowSensibly(event.win)
      end,
    })

    vim.keymap.set("n", "q", ExitSensibly, { buf = event.buf, silent = true, desc = "Exit help" })
  end,
})

-- Zig

vim.cmd([[autocmd BufWritePost *.zig lua FormatZigUnlessLsp()]])

function FormatZigUnlessLsp()
  local zls_clients = vim.lsp.get_clients({ bufnr = 0, name = "zls" })
  if #zls_clients >= 1 then
    return
  end

  vim.cmd([[silent !zig fmt %]])
end

-- Set colorscheme

local uv = require("luv")

if uv.os_gethostname() == "msi" then
  Colorscheme = "gruvbox"
else
  Colorscheme = "dracula"
end

-- Lazyvim

local function setup_lazyvim()
  local lazypath = vim.fn.stdpath("data") .. "/lazy/lazy.nvim"
  if not vim.uv.fs_stat(lazypath) then
    local lazyrepo = "https://github.com/folke/lazy.nvim.git"
    local out = vim.fn.system({ "git", "clone", "--filter=blob:none", "--branch=stable", lazyrepo, lazypath })
    if vim.v.shell_error ~= 0 then
      vim.api.nvim_echo({
        { "Failed to clone lazy.nvim:\n", "ErrorMsg" },
        { out, "WarningMsg" },
        { "\nPress any key to exit..." },
      }, true, {})
      vim.fn.getchar()
      os.exit(1)
    end
  end
  vim.opt.rtp:prepend(lazypath)
end

setup_lazyvim()

local lazy_event = require("lazy.core.handler.event")
lazy_event.mappings.LazyFile = { id = "LazyFile", event = { "BufReadPost", "BufNewFile", "BufWritePre" } }
lazy_event.mappings["User LazyFile"] = lazy_event.mappings.LazyFile

-- Setup lazy.nvim
require("lazy").setup({
  spec = {
    -- import your plugins from a lua/plugins directory
    { import = "plugins" },
    { import = "plugins/languages" },

    {
      "folke/lazydev.nvim",
      lazy = true,
      ft = "lua",
      cmd = "LazyDev",
      opts = {
        library = {
          { path = "${3rd}/luv/library", words = { "vim%.uv" } },
          { path = "LazyVim", words = { "LazyVim" } },
          { path = "snacks.nvim", words = { "Snacks" } },
          { path = "lazy.nvim", words = { "LazyVim" } },
          { path = "nvim-lspconfig/lua/lspconfig/types/lsp", words = { "lspconfig%.settings%." } },
        },
      },
    },

    {
      "stevearc/oil.nvim",
      lazy = true,
      event = "LazyFile",
      cmd = { "Oil" },
      opts = {
        default_file_explorer = true,
      },
      config = true,
    },

    {
      "dmtrKovalenko/fff",
      lazy = false,
      build = function()
        require("fff.download").download_or_build_binary()
      end,
      keys = {
        {
          "<leader><space>",
          function()
            require("fff").find_files()
          end,
          desc = "Find files",
        },
        {
          "<leader>/",
          function()
            require("fff").live_grep()
          end,
          desc = "Live search",
        },
      },
    },
  },
  -- Configure any other settings here. See the documentation for more details.
  -- colorscheme that will be used when installing plugins.
  install = { colorscheme = { Colorscheme } },
  -- automatically check for plugin updates
  -- checker = { enabled = true },
  change_detection = { enabled = false },
})

vim.cmd([[colorscheme ]] .. Colorscheme)

vim.keymap.set("n", "<Leader>cl", "<CMD>:Lazy<CR>", { silent = true, desc = "Open lazy.nvim UI" })
vim.keymap.set("n", "<Leader>cm", "<CMD>:Mason<CR>", { silent = true, desc = "Open mason UI" })
