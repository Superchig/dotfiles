return {
  {
    "nvim-treesitter/nvim-treesitter",
    build = ":TSUpdate",
    opts = {},
  },

  {
    "neovim/nvim-lspconfig",
    config = function()
      vim.lsp.config("zls", {
        settings = {
          zls = {
            build_on_save_args = {"-fincremental"},
          },
        },
      })

      vim.keymap.set(
        "n",
        "[e",
        function()
          vim.diagnostic.jump({ severity = vim.diagnostic.severity.ERROR, count = -1 })
        end,
        {
          silent = true,
          desc = "Go to previous error",
        }
      )

      vim.keymap.set(
        "n",
        "]e",
        function()
          vim.diagnostic.jump({ severity = vim.diagnostic.severity.ERROR, count = 1 })
        end,
        {
          silent = true,
          desc = "Go to next error",
        }
      )
      
      vim.keymap.set("n", "<Leader>cd", vim.diagnostic.open_float, { silent = true, desc = "Show diagnostics in floating window" })
    end,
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
      "stevearc/conform.nvim",
    },
    cmd = { "Mason", "MasonInstall" },
    ft = { "lua", "zig" },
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

  {
    "folke/trouble.nvim",
    cmd = "Trouble",
    opts = {},
    keys = {
      {
        "<leader>xx",
        "<cmd>Trouble diagnostics toggle<cr>",
        desc = "Diagnostics (Trouble)",
      },
    }
  },
}
