rex.action({
	name = "broadcast",
	title = "Broadcast Keystrokes to Tab",
	description = "Open a pane below that forwards its keystrokes to every other pane in the tab. Ctrl-\\ stops it.",
	run = function(ctx)
		local err = select(
			2,
			rex.session.new_split({
				anchor_id = ctx.block_id,
				direction = "vertical",
				side = "after",
				ratio = 0.85,
				focus = true,
				layout = rex.layout.block({
					flavor = "com.superlogical.terminal.shell",
					options = {
						command = { os.getenv("HOME") .. "/.config/rex/bin/rex-broadcast" },
						shell = "none",
					},
				}),
			})
		)
		if err ~= nil then
			error(err, 0)
		end
	end,
})

rex.bind(prefix .. ">b", "broadcast")
