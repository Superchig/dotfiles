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
}
