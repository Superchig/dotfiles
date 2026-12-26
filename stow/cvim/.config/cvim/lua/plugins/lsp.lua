return {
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
    "saghen/blink.cmp",
    version = "*",
    dependencies = {
      "saghen/blink.lib",
    },
    build = function()
      require("blink.cmp").download():pwait()
    end,
    ---@module "blink.cmp"
    ---@type blink.cmp.Config
    opts = {
      enabled = function()
        return vim.tbl_contains({ "lua", "python" }, vim.bo.filetype)
      end,
      fuzzy = { implementation = "rust" },
      keymap = {
        preset = "enter",
      },
      cmdline = {
        -- keymap = { preset = "inherit" },
        completion = { menu = { auto_show = true } },
      },
      completion = {
        list = {
          selection = {
            preselect = false,
          },
        },
      },
    },
  },
}
