return {
  -- Good old vim-surround
  {
    "tpope/vim-surround",
  },

  {
    "Superchig/vim-markdown",
    config = function()
      vim.g.vim_markdown_new_list_item_indent = 2
      vim.g.vim_markdown_folding_style_pythonic = 1
      vim.g.vim_markdown_folding_level = 6
      -- Disable concealing of markdown syntax
      vim.g.vim_markdown_conceal = 0
      vim.g.vim_markdown_folding_disabled = 1

      vim.cmd([[autocmd FileType markdown setlocal nospell]])
    end,
  },

  -- TODO(Chris): Create an override.lua file for overriding existing plugin configs
  {
    "RRethy/vim-illuminate",
    keys = {
      { "]]", "<Plug>Markdown_MoveToNextHeader", desc = "Next Header" },
      { "[[", "<Plug>Markdown_MoveToPreviousHeader", desc = "Prev Header" },
    },
  },

  {
    "RRethy/vim-illuminate",
    keys = {
      { "]]", "<Plug>Markdown_MoveToNextHeader", desc = "Next Header" },
      { "[[", "<Plug>Markdown_MoveToPreviousHeader", desc = "Prev Header" },
    },
  },

  {
    "hallison/vim-rdoc",
  },

  {
    "earthly/earthly.vim",
    config = function()
      vim.cmd([[autocmd Filetype Earthfile setlocal shiftwidth=4]])
    end,
  },

  {
    "ChrisWellsWood/roc.vim",
  },

  {
    "HiPhish/Info.vim",
    init = function()
      vim.cmd([[autocmd Filetype info nnoremap <buffer> <localleader>n <cmd>InfoNext<cr>]])
      vim.cmd([[autocmd Filetype info nnoremap <buffer> <localleader>p <cmd>InfoPrev<cr>]])
      vim.cmd([[autocmd Filetype info nnoremap <buffer> <localleader>u <cmd>InfoUp<cr>]])

      vim.cmd([[autocmd Filetype info nnoremap <buffer> <localleader>l <cmd>InfoNext<cr>]])
      vim.cmd([[autocmd Filetype info nnoremap <buffer> <localleader>h <cmd>InfoPrev<cr>]])
      vim.cmd([[autocmd Filetype info nnoremap <buffer> <localleader>k <cmd>InfoUp<cr>]])

      vim.cmd([[autocmd Filetype info nnoremap <buffer> <localleader>m <cmd>Menu<cr>]])

      vim.cmd([[autocmd Filetype info nnoremap <buffer> q <cmd>bdelete<cr>]])

      vim.cmd([[autocmd Filetype info nmap <buffer> <cr> K]])
    end,
  },

  {
    "stevearc/oil.nvim",
    opts = {
      default_file_explorer = false,
    },
  },

  {
    dir = "~/.config/nvim/custom-plugins/vanjs-import",
    config = function()
      local vanjs = require("vanjs-import")
      vim.keymap.set("n", "<leader>vi", vanjs.add_vanjs_import, { desc = "Add VanJS import" })
    end,
  },

  {
    "mfussenegger/nvim-dap",
    config = function()
      local dap = require("dap")
      dap.adapters.clojure = {
        type = "executable",
        command = "clojure",
        args = {
          "-Sdeps",
          '{:deps {uk.me.oli/clojure-dap {:mvn/version "RELEASE"}}}',
          "-X",
          "clojure-dap.main/run",
        },
      }

      dap.configurations.clojure = {
        {
          name = "Attach to nREPL",
          type = "clojure",
          request = "attach",
        },
      }
    end,
  },

  {
    "igorlfs/nvim-dap-view",
    dependencies = { "nvim-dap" },
  },

  {
    "vlime/vlime",
    dependencies = { "dundalek/parpar.nvim" },
    init = function()
      vim.cmd([[autocmd BufRead vlime.txt setlocal filetype=help]])

      vim.cmd(
        [[autocmd Filetype vlime_repl,vlime_inspector,vlime_xref,vlime_notes,vlime_threads,vlime_server,vlime_preview,vlime_arglist,vlime_input,vlime_trace,vlime_mrepl nnoremap <buffer> q :close<cr>]]
      )
      vim.cmd([[autocmd Filetype vlime_sldb nmap <buffer> q a]])
    end,
  },

  {
    "julienvincent/nvim-paredit",
    lazy = true,
  },

  {
    "gpanders/nvim-parinfer",
    lazy = true,
  },

  {
    "dundalek/parpar.nvim",
    lazy = true,
    dependencies = { "gpanders/nvim-parinfer", "julienvincent/nvim-paredit" },
    config = function()
      local paredit = require("nvim-paredit")
      paredit.setup({
        -- Pass any nvim-paredit options here
        indent = {
          enabled = true,
        },
      })
    end,
  },

  {
    "Olical/conjure",
    ft = { "clojure", "racket", "scheme", "janet", "fennel" },
    dependencies = { "dundalek/parpar.nvim" },
  },
}
