return {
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
        on_colors = function() end,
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
    "catppuccin/nvim",
    name = "catppuccin",
    priority = 1000,
  },
}
