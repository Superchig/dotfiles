return {
  {
    "folke/which-key.nvim",
    event = "VeryLazy",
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
}
