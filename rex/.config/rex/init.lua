rex.bind("ctrl+shift+t", "client.tab.new")
rex.bind("ctrl+a>c", "client.tab.new")
rex.bind("ctrl+a>n", "client.tab.next")
rex.bind("ctrl+a>p", "client.tab.previous")
rex.bind("ctrl+a>x", "pane.close")
rex.bind("ctrl+a>shift+x", "client.tab.close")
rex.bind("ctrl+a>r", "client.tab.rename")
rex.bind("ctrl+a>shift+left", "client.tab.move.backward")
rex.bind("ctrl+a>shift+right", "client.tab.move.forward")
rex.bind("ctrl+a>1", "client.tab.goto", { index = 1 })
rex.bind("ctrl+a>2", "client.tab.goto", { index = 2 })
rex.bind("ctrl+a>3", "client.tab.goto", { index = 3 })
rex.bind("ctrl+a>4", "client.tab.goto", { index = 4 })
rex.bind("ctrl+a>5", "client.tab.goto", { index = 5 })
rex.bind("ctrl+a>6", "client.tab.goto", { index = 6 })
rex.bind("ctrl+a>7", "client.tab.goto", { index = 7 })
rex.bind("ctrl+a>8", "client.tab.goto", { index = 8 })
rex.bind("ctrl+a>9", "client.tab.goto", { index = 9 })
rex.bind("ctrl+a>0", "client.tab.goto", { index = 10 })

rex.bind("ctrl+shift+enter", "pane.split.auto")
rex.bind("ctrl+a>s", "pane.split", { direction = "down" })
rex.bind("ctrl+a>v", "pane.split", { direction = "right" })
rex.bind("ctrl+h", "pane.focus", { direction = "left" })
rex.bind("ctrl+j", "pane.focus", { direction = "down" })
rex.bind("ctrl+k", "pane.focus", { direction = "up" })
rex.bind("ctrl+l", "pane.focus", { direction = "right" })

rex.bind("ctrl+a>shift+h", "pane.resize", { direction = "left", amount = 5 })
rex.bind("ctrl+a>shift+j", "pane.resize", { direction = "down", amount = 5 })
rex.bind("ctrl+a>shift+k", "pane.resize", { direction = "up", amount = 5 })
rex.bind("ctrl+a>shift+l", "pane.resize", { direction = "right", amount = 5 })

rex.bind("ctrl+a>a", "pane.send_key", { key = "ctrl+a" })
rex.bind("ctrl+a>ctrl+a", "pane.send_key", { key = "ctrl+a" })
rex.bind("ctrl+a>l", "pane.send_key", { key = "ctrl+l" })

rex.action{
	name = "broadcast",
	title = "Broadcast Keystrokes to Tab",
	description = "Open a pane below that forwards its keystrokes to every other pane in the tab. Ctrl-\\ stops it.",
	run = function(ctx)
		local err = select(2, rex.session.new_split{
			anchor_id = ctx.block_id,
			direction = "vertical",
			side = "after",
			ratio = 0.85,
			focus = true,
			layout = rex.layout.block{
				flavor = "com.superlogical.terminal.shell",
				options = {
					command = { os.getenv("HOME") .. "/.config/rex/bin/rex-broadcast" },
					shell = "none",
				},
			},
		})
		if err ~= nil then error(err, 0) end
	end,
}
rex.bind("ctrl+a>b", "broadcast")
