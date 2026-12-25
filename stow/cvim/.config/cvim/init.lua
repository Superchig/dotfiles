vim.opt.relativenumber = true
vim.opt.number = true

vim.opt.hlsearch = false

vim.opt.clipboard = "unnamedplus"

vim.opt.expandtab = true
vim.opt.shiftwidth = 2

vim.opt.cursorline = true

vim.opt.ttimeoutlen = 0

-- Make sure to setup `mapleader` and `maplocalleader` before
-- loading lazy.nvim so that mappings are correct.
-- This is also a good place to setup other settings (vim.opt)
vim.g.mapleader = " "
vim.g.maplocalleader = "\\"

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

local function setup_lazyvim()
  local lazypath = vim.fn.stdpath("data") .. "/lazy/lazy.nvim"
  if not (vim.uv or vim.loop).fs_stat(lazypath) then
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

-- Setup lazy.nvim
require("lazy").setup({
  spec = {
    -- import your plugins from a lua/plugins directory
    -- { import = "plugins" },
    {
      "ellisonleao/gruvbox.nvim",
      priority = 1000,
      opts = {
        overrides = {
          LspReferenceText = { bg = "#57514e" },
          LspReferenceRead = { bg = "#57514e" },
          LspReferenceWrite = { bg = "#57514e" },
          ["@comment"] = { link = "GruvboxYellowBold" },
        },
      },
    },

    {
      "folke/tokyonight.nvim",
      priority = 1000,
      config = function()
        --- From https://github.com/folke/tokyonight.nvim/discussions/685
        local styles = require("tokyonight.colors").styles
        styles.moon = vim.tbl_extend("force", styles.moon --[[@as Palette]], {
          customized_style = "moon",
        })
        require("tokyonight").setup({
          on_highlights = function(highlights, colors)
            local style_name = colors["customized_style"]
            if style_name == "moon" then
              highlights.Comment = {
                fg = "#ffd8ab",
                bold = true,
              }
            end
          end,
        })
      end,
    },

    {
      "Mofiqul/dracula.nvim",
      lazy = false,
      priority = 1000,
      opts = {
        overrides = {
          Comment = { fg = "#FFFFA5", bold = true },
        },
      },
      config = function(_, opts)
        require("dracula").setup(opts)
        vim.cmd([[colorscheme dracula]])
      end,
    },

    {
      "nvim-treesitter/nvim-treesitter",
      build = ":TSUpdate",
      opts = {},
    },

    {
      "neovim/nvim-lspconfig",
    },

    {
      "mason-org/mason.nvim",
      lazy = true,
      opts = {
        firewall = {
          enabled = true,
        },
      },
      config = true,
    },

    {
      "mason-org/mason-lspconfig.nvim",
      lazy = true,
      opts = {},
      dependencies = {
        "mason-org/mason.nvim",
        "neovim/nvim-lspconfig",
      },
      cmd = { "Mason", "MasonInstall" },
      ft = { "lua" },
    },

    {
      "nvim-mini/mini.nvim",
      priority = 1000,
      config = function()
        require("mini.surround").setup({
          mappings = {
            add = "ys",
            delete = "ds",
            find = "",
            find_left = "",
            highlight = "",
            replace = "cs",
          },
          search_method = "cover_or_next",
        })

        require("mini.icons").setup({})

        require("mini.pairs").setup({})

        -- Remap adding surrounding to Visual mode selection
        vim.keymap.del("x", "ys")
        vim.keymap.set("x", "S", [[:<C-u>lua MiniSurround.add('visual')<CR>]], { silent = true })

        -- Make special mapping for "add surrounding for line"
        vim.keymap.set("n", "yss", "ys_", { remap = true })
      end,
    },

    {
      "catppuccin/nvim",
      name = "catppuccin",
      priority = 1000,
    },

    {
      "folke/snacks.nvim",
      priority = 1000,
      lazy = false,
      ---@type snacks.Config
      opts = {
        dashboard = { enabled = true },
        picker = { enabled = true },
        statuscolumn = {
          left = { "mark" },
          enabled = true,
        },
      },
    },

    {
      "folke/which-key.nvim",
      event = "VeryLazy",
    },

    {
      "dmtrKovalenko/fff",
      lazy = false,
      build = function()
        require("fff.download").download_or_build_binary()
      end,
      keys = {
        { "<leader><space>", function() require("fff").find_files() end, desc = "Find files" },
        { "<leader>/", function() require("fff").live_grep() end, desc = "Live search" },
      },
    },

    {
      "nvim-lualine/lualine.nvim",
      dependencies = { "nvim-tree/nvim-web-devicons" },
      config = true,
    },

    {
      "lewis6991/gitsigns.nvim",
    },

    {
      "akinsho/bufferline.nvim",
      config = true,
      dependencies = "nvim-tree/nvim-web-devicons",
    },
  },
  -- Configure any other settings here. See the documentation for more details.
  -- colorscheme that will be used when installing plugins.
  install = { colorscheme = { "default" } },
  -- automatically check for plugin updates
  -- checker = { enabled = true },
})
