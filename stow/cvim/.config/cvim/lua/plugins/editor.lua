return {
  {
    "folke/which-key.nvim",
    event = "VeryLazy",
  },

  {
    "nvim-lualine/lualine.nvim",
    dependencies = { "nvim-tree/nvim-web-devicons" },
    opts = {
      sections = {
        lualine_a = { "mode" },
        lualine_b = {
          "branch",
          "diff",
          {
            "diagnostics",
            sources = { "nvim_workspace_diagnostic" },
          },
        },
        lualine_c = { "filename" },
        lualine_x = { "encoding", "fileformat", "filetype" },
        lualine_y = { "progress" },
        lualine_z = { "location" },
      },
    },
    config = true,
  },

  {
    "lewis6991/gitsigns.nvim",
    lazy = true,
    event = "VeryLazy",
  },

  {
    "akinsho/bufferline.nvim",
    lazy = true,
    event = "LazyFile",
    opts = {
      options = {
        always_show_bufferline = false,
      },
    },
    dependencies = "nvim-tree/nvim-web-devicons",
  },
}
