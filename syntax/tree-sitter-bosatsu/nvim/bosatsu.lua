-- Resolve the parser and queries relative to this file, even when Neovim
-- starts outside the checkout. Load them on the first Bosatsu buffer.
local source = debug.getinfo(1, "S").source:sub(2)
local root = vim.fn.fnamemodify(source, ":p:h:h")
local loaded = false

vim.filetype.add({ extension = { bosatsu = "bosatsu" } })

vim.api.nvim_create_autocmd("FileType", {
  group = vim.api.nvim_create_augroup("BosatsuTreeSitter", { clear = true }),
  pattern = "bosatsu",
  callback = function(event)
    if not loaded then
      assert(vim.treesitter.language.add("bosatsu", {
        path = root .. "/.tree-sitter/bosatsu.so",
      }))
      for _, name in ipairs({ "highlights", "folds", "locals", "indents", "textobjects", "tags" }) do
        local lines = vim.fn.readfile(root .. "/queries/" .. name .. ".scm")
        vim.treesitter.query.set("bosatsu", name, table.concat(lines, "\n"))
      end
      loaded = true
    end
    vim.treesitter.start(event.buf, "bosatsu")
  end,
})
