import { View, div } from "gpui-kit";
import { v_flex } from "gpui-base";
import { closeOverlay, props, run, theme } from "herdr";

// 5 cells at the configured font, matching kitty and Rex.
const STEP = { left: 40, right: 40, up: 95, down: 95 };
const KEYS = { h: "left", j: "down", k: "up", l: "right", left: "left", down: "down", up: "up", right: "right" };
const MODIFIER_KEYS = new Set(["shift", "control", "ctrl", "alt", "platform", "cmd", "function", "fn", "capslock"]);

const resize = (direction) => run("pane.resize", { direction, px: STEP[direction] });

// Herdr has no bottom placement: a huge offset clamps to the edge, and this transparent strip lifts the box off it.
const BOTTOM_GAP = 24;

// Opened by the prefix mod: resizes on hjkl/arrows (held keys repeat) until any other key.
export default class Resize extends View {
  init(_props, cx) {
    this.handle = cx.focus_handle();
    this.handle.focus();
  }

  press(e) {
    if (MODIFIER_KEYS.has(e.key)) return;
    const direction = KEYS[e.key];
    if (direction && !e.modifiers.control && !e.modifiers.alt && !e.modifiers.platform) return resize(direction);
    closeOverlay(props().overlay);
  }

  render() {
    const t = theme();
    return v_flex()
      .id("resize")
      .track_focus(this.handle)
      .on_key_down((e, cx) => {
        cx.stop_propagation();
        this.press(e);
      })
      .size_full()
      .pb(BOTTOM_GAP)
      .child(
        v_flex()
          .flex_1()
          .justify_center()
          .px(16)
          .gap(4)
          .bg(t.popover)
          .border(1).border_color(t.border).rounded(8).shadow_md()
          .text_size(12)
          .child(div().text_color(t.accent).child("Resizing pane: hjkl or arrows"))
          .child(div().text_color(t.muted).child("any other key stops"))
      );
  }
}
