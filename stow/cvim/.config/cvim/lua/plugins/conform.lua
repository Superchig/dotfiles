local function find_formatters()
  local mason_reg = require("mason-registry")
  local formatters = {}
  local formatters_by_ft = {}

  -- Add diff lang vs filetype
  local keymap = {
    ["c++"] = "cpp",
    ["c#"] = "cs",
  }

  -- Add diff conform vs mason
  local name_map = {
    ["ruff"] = "ruff_format",
  }

  for _, pkg in pairs(mason_reg.get_installed_packages()) do
    for _, type in pairs(pkg.spec.categories) do
      -- Only act upon a formatter
      if type == "Formatter" then
        -- If formatter doesn't have a builtin config, create our own from a generic template
        if not require("conform").get_formatter_config(pkg.spec.name) then
          -- The key of the entry to this table
          -- is the name of the bare executable
          -- The actual value may not be the absolute path
          -- in some cases
          local bin = next(pkg.spec.bin)
          -- This should be replaced by a function
          -- that queries the configured mason install path
          local prefix = vim.fn.stdpath("data") .. "/mason/bin/"

          formatters[pkg.spec.name] = {
            command = prefix .. bin,
            args = { "$FILENAME" },
            stdin = true,
            require_cwd = false,
          }
        end

        -- Finally, add the formatter to its compatible filetype(s)
        for _, ft in pairs(pkg.spec.languages) do
          local ftl = string.lower(ft)
          -- local ready = mason_reg.get_package(pkg.spec.name):is_installed()
          local ready = pkg:is_installed()
          if ready then
            if keymap[ftl] ~= nil then
              ftl = keymap[ftl]
            end
            if name_map[pkg.spec.name] ~= nil then
              pkg.spec.name = name_map[pkg.spec.name]
            end
            formatters_by_ft[ftl] = formatters_by_ft[ftl] or {}
            table.insert(formatters_by_ft[ftl], pkg.spec.name)
          end
        end
      end
    end
  end

  return {
    formatters = formatters,
    formatters_by_ft = formatters_by_ft,
  }
end

return {
  {
    "stevearc/conform.nvim",
    lazy = true,
    opts = function()
      vim.o.formatexpr = "v:lua.require'conform'.formatexpr()"

      local f = find_formatters()

      return {
        format_on_save = {
          lsp_fallback = true,
          timeout_ms = 500,
        },
        formatters = f.formatters,
        formatters_by_ft = f.formatters_by_ft,
      }
    end,
  },
}
