import { View, div } from "gpui-kit";
import { h_flex, v_flex } from "gpui-base";
import { closeOverlay, focused, openOverlay, props, run, theme } from "herdr";

const sendKey = (keys) => (terminal) => run("terminal.send_key", { keys, terminal });
const command = (name, args = {}) => () => run(name, args);
// 5 cells at the configured font, matching kitty and Rex.
const resize = (direction, px) => command("pane.resize", { direction, px });

const ACTIONS = {
  "c": command("tab.new"),
  "n": command("tab.next"),
  "p": command("tab.prev"),
  "x": command("pane.close"),
  "shift-x": command("tab.close"),
  "r": command("tab.rename"),
  "shift-left": command("tab.move", { by: -1 }),
  "shift-right": command("tab.move", { by: 1 }),
  "s": command("pane.split", { direction: "down" }),
  "v": command("pane.split", { direction: "right" }),
  "h": command("pane.go", { direction: "left" }),
  "j": command("pane.go", { direction: "down" }),
  "k": command("pane.go", { direction: "up" }),
  "l": command("pane.go", { direction: "right" }),
  "shift-h": resize("left", 40),
  "shift-j": resize("down", 95),
  "shift-k": resize("up", 95),
  "shift-l": resize("right", 40),
  "b": () => openOverlay({ mod: "broadcast", kind: "popup", at: "top", offset: 40, width: 420, height: 64 }),
  "a": sendKey("ctrl-a"),
  "ctrl-a": sendKey("ctrl-a"),
  "ctrl-l": sendKey("ctrl-l"),
  "?": command("app.help"),
  "shift-/": command("app.help"),
  "shift-?": command("app.help"),
};
for (let i = 1; i <= 10; i++) ACTIONS[String(i % 10)] = command("tab.select", { index: i });

const HINTS = [
  [["c", "new tab"], ["n / p", "next / prev tab"], ["1-0", "go to tab"], ["r", "rename tab"], ["⇧← / ⇧→", "move tab"], ["⇧x", "close tab"]],
  [["s", "split down"], ["v", "split right"], ["hjkl", "focus pane"], ["⇧hjkl", "resize pane"], ["x", "close pane"]],
  [["a", "send ctrl+a"], ["⌃l", "clear screen"], ["b", "broadcast"], ["?", "all keys"], ["esc", "cancel"]],
];

const MODIFIER_KEYS = new Set(["shift", "control", "ctrl", "alt", "platform", "cmd", "function", "fn", "capslock"]);

export default class Prefix extends View {
  init(_props, cx) {
    this.terminal = focused()?.terminal;
    this.handle = cx.focus_handle();
    this.handle.focus();
  }

  press(e) {
    if (e.is_held || MODIFIER_KEYS.has(e.key)) return;
    const m = e.modifiers;
    const chord = [m.control && "ctrl", m.alt && "alt", m.platform && "cmd", m.shift && "shift", e.key].filter(Boolean).join("-");
    closeOverlay(props().overlay);
    ACTIONS[chord]?.(this.terminal);
  }

  render() {
    const t = theme();
    return h_flex()
      .id("prefix")
      .track_focus(this.handle)
      .on_key_down((e, cx) => {
        cx.stop_propagation();
        this.press(e);
      })
      .size_full()
      .items_start()
      .p(16)
      .gap(16)
      .bg(t.popover)
      .text_size(12)
      .children(
        HINTS.map((column) =>
          v_flex().flex_1().gap(8).children(
            column.map(([keys, label]) =>
              h_flex().gap(8)
                .child(div().w(52).text_color(t.accent).child(keys))
                .child(div().text_color(t.muted).child(label))))),
      );
  }
}
