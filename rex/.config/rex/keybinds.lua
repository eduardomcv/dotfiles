rex.bind("ctrl+shift+t", "client.tab.new")
rex.bind("ctrl+shift+enter", "pane.split.auto")

-- Prefix bindings (see `prefix` in init.lua)
rex.bind(prefix .. ">c", "client.tab.new")
rex.bind(prefix .. ">n", "client.tab.next")
rex.bind(prefix .. ">p", "client.tab.previous")
rex.bind(prefix .. ">x", "pane.close")
rex.bind(prefix .. ">shift+x", "client.tab.close")
rex.bind(prefix .. ">r", "client.tab.rename")
rex.bind(prefix .. ">shift+left", "client.tab.move.backward")
rex.bind(prefix .. ">shift+right", "client.tab.move.forward")
rex.bind(prefix .. ">1", "client.tab.goto", { index = 1 })
rex.bind(prefix .. ">2", "client.tab.goto", { index = 2 })
rex.bind(prefix .. ">3", "client.tab.goto", { index = 3 })
rex.bind(prefix .. ">4", "client.tab.goto", { index = 4 })
rex.bind(prefix .. ">5", "client.tab.goto", { index = 5 })
rex.bind(prefix .. ">6", "client.tab.goto", { index = 6 })
rex.bind(prefix .. ">7", "client.tab.goto", { index = 7 })
rex.bind(prefix .. ">8", "client.tab.goto", { index = 8 })
rex.bind(prefix .. ">9", "client.tab.goto", { index = 9 })
rex.bind(prefix .. ">0", "client.tab.goto", { index = 10 })

rex.bind(prefix .. ">s", "pane.split", { direction = "down" })
rex.bind(prefix .. ">v", "pane.split", { direction = "right" })

rex.bind(prefix .. ">shift+h", "pane.resize", { direction = "left", amount = 5 })
rex.bind(prefix .. ">shift+j", "pane.resize", { direction = "down", amount = 5 })
rex.bind(prefix .. ">shift+k", "pane.resize", { direction = "up", amount = 5 })
rex.bind(prefix .. ">shift+l", "pane.resize", { direction = "right", amount = 5 })

rex.bind(prefix .. ">shift+/", "client.key_hints.show")

rex.bind(prefix .. ">a", "pane.send_key", { key = prefix })
rex.bind(prefix .. ">" .. prefix, "pane.send_key", { key = prefix })
-- pane.send_key re-enters key resolution and hits the ctrl+l focus binding; writing the byte bypasses it
rex.bind(prefix .. ">ctrl+l", function(ctx)
	rex.block.call("com.superlogical.terminal", "write", { block_id = ctx.block_id, data = "\f" })

	return true
end)
