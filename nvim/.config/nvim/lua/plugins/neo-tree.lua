return {
  {
    "nvim-neo-tree/neo-tree.nvim",
    opts = {
      filesystem = {
        -- Make `.` and `<bs>` update this tab's working directory. Telescope
        -- reads that directory when `<leader>g/` invokes live_grep.
        bind_to_cwd = true,
      },
    },
  },
}
