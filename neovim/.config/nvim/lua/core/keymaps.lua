local kset = vim.keymap.set

-- Delete without yank
kset("n", "x", [["_x]], { desc = "Delete without yanking" })
kset("v", "x", [["_d]], { desc = "Delete without yanking" })

-- Increment/decrement
kset("n", "+", "<C-a>")
kset("n", "-", "<C-x>")

-- Tab creation
kset("n", "<leader>tn", "<cmd>tabnew<cr>", { desc = "Create new tab" })
kset("n", "<leader>tc", "<cmd>tabclose<cr>", { desc = "Close tab" })

-- Open command line in lua mode
kset("n", "<leader>:", ":lua ", { desc = "Open command line in lua mode" })

-- Clear multicursors; the built-in <C-l> that does this is taken by window navigation
kset("n", "<Esc>", function()
	local ns = vim.api.nvim_create_namespace("nvim.multicursor")
	vim.api.nvim_buf_clear_namespace(0, ns, 0, -1)
	vim.cmd.nohlsearch()
end, { desc = "Clear multicursors and search highlight" })
