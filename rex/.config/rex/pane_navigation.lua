-- Rex has no per-binding conditions, so these foreground programs get the key (returning false passes it through)
local terminal = "com.superlogical.terminal"
local passthrough_processes = { nvim = true, vim = true, opencode = true }

local function focus(ctx, dir)
	rex.call("session.focus_direction", { session_id = ctx.session_id, direction = dir })
end

local function focus_or_passthrough(dir)
	return function(ctx)
		local ok, proc = pcall(rex.block.call, terminal, "process", { block_id = ctx.block_id })
		local fg = ok and proc and proc.foreground

		if fg and passthrough_processes[fg.name] then
			return false
		end

		focus(ctx, dir)

		return true
	end
end

local directions = { h = "left", j = "down", k = "up", l = "right" }

for key, dir in pairs(directions) do
	rex.bind("ctrl+" .. key, focus_or_passthrough(dir))
	-- Always switches panes, even when a passthrough program has the foreground
	rex.bind(prefix .. ">" .. key, function(ctx)
		focus(ctx, dir)

		return true
	end)
end
