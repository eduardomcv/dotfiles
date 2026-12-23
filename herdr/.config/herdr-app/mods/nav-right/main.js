import { View, div } from "gpui-kit";
import { checking, closeOverlay, focused, panes, props, run } from "herdr";

// keys.json has no conditions, mod.open takes no props and mods can't share code, so each direction is
// a copy of this mod that acts once and closes. Keep the nav-* copies in sync.
const DIRECTION = "right";
const KEY = "ctrl-l";
// fzf is listed in programs.json; unlisted programs all report the key "program".
const PASSTHROUGH = new Set(["nvim", "vim", "opencode", "fzf"]);

export default class PaneNav extends View {
  init(_props, cx) {
    if (checking()) return;
    cx.spawn(async () => {
      const pane = panes().find((p) => p.pane === focused()?.pane);
      closeOverlay(props().overlay);
      const alone = panes().filter((p) => p.tab === pane?.tab).length === 1;
      if (pane?.terminal && (alone || PASSTHROUGH.has(pane.program.key))) {
        run("terminal.send_key", { keys: KEY, terminal: pane.terminal });
      } else {
        run("pane.go", { direction: DIRECTION });
      }
    });
  }

  render() {
    return div();
  }
}
