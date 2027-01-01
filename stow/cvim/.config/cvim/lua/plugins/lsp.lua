return {
  {
    "nvim-treesitter/nvim-treesitter",
    build = ":TSUpdate",
    opts = {},
  },

  {
    "neovim/nvim-lspconfig",
    lazy = true,
    config = function()
      vim.lsp.config("zls", {
        settings = {
          zls = {
            build_on_save_args = { "-fincremental" },
          },
        },
      })

      vim.lsp.config("tinymist", {
        settings = {
          formatterMode = "typstyle",
          exportPdf = "onType",
          semanticTokens = "disable",
        },
      })

      vim.keymap.set("n", "[e", function()
        vim.diagnostic.jump({ severity = vim.diagnostic.severity.ERROR, count = -1 })
      end, {
        silent = true,
        desc = "Go to previous error",
      })

      vim.keymap.set("n", "]e", function()
        vim.diagnostic.jump({ severity = vim.diagnostic.severity.ERROR, count = 1 })
      end, {
        silent = true,
        desc = "Go to next error",
      })

      vim.keymap.set(
        "n",
        "<Leader>cd",
        vim.diagnostic.open_float,
        { silent = true, desc = "Show diagnostics in floating window" }
      )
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
    event = "LazyFile",
    opts = {},
    dependencies = {
      "mason-org/mason.nvim",
      "neovim/nvim-lspconfig",
      "stevearc/conform.nvim",
      "blink.cmp",
    },
    cmd = { "Mason", "MasonInstall" },
  },

  {
    "saghen/blink.cmp",
    lazy = true,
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
      fuzzy = { implementation = "rust" },
      keymap = {
        preset = "enter",
      },
      cmdline = {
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
    },
  },
}
