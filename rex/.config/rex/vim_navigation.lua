-- Rex has no per-binding conditions, so vim/nvim in the foreground gets the key (returning false passes it through)
local terminal = "com.superlogical.terminal"
local vim_processes = { nvim = true, vim = true }

local function focus_or_passthrough(dir)
	return function(ctx)
		local ok, proc = pcall(rex.block.call, terminal, "process", { block_id = ctx.block_id })
		local fg = ok and proc and proc.foreground

		if fg and vim_processes[fg.name] then
			return false
		end

		rex.call("session.focus_direction", { session_id = ctx.session_id, direction = dir })

		return true
	end
end

rex.bind("ctrl+h", focus_or_passthrough("left"))
rex.bind("ctrl+j", focus_or_passthrough("down"))
rex.bind("ctrl+k", focus_or_passthrough("up"))
rex.bind("ctrl+l", focus_or_passthrough("right"))
