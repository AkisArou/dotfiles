require("mini.cursorword").setup()

require("mini.surround").setup()

-- Don't auto-pair quotes next to identifier characters or after a backslash.
local quote_neigh_pattern = "^[^%w_$\\][^%w_$]$"

require("mini.pairs").setup({
  mappings = {
    ['"'] = { neigh_pattern = quote_neigh_pattern },
    ["'"] = { neigh_pattern = quote_neigh_pattern },
    ["`"] = { neigh_pattern = quote_neigh_pattern },
    ["<"] = { action = "open", pair = "<>", neigh_pattern = ".[%(]", register = { cr = false } },
  },
})

require("mini.ai").setup({
  custom_textobjects = {
    b = false,
  },
})

require("mini.git").setup()

vim.keymap.set({ "n", "x" }, "<leader>gmc", "<Cmd>lua MiniGit.show_at_cursor()<CR>", { desc = "Show at cursor" })
vim.keymap.set(
  { "n", "x", "v" },
  "<leader>gmr",
  "<Cmd>lua MiniGit.show_range_history()<CR>",
  { desc = "Show range history" }
)

vim.api.nvim_create_autocmd("FileType", {
  pattern = { "git" },
  callback = function(event)
    vim.keymap.set("n", "<C-]>", "<Cmd>lua MiniGit.show_diff_source()<CR>", {
      buffer = event.buf,
      silent = true,
      desc = "Show diff source",
    })
  end,
})

vim.api.nvim_create_autocmd("BufWinEnter", {
  callback = function(ev)
    local buf = ev.buf
    local name = vim.api.nvim_buf_get_name(buf)

    if name:match("git show$") then
      vim.bo[buf].filetype = "gitcommit"
    end
  end,
})
