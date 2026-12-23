import { View, div } from "gpui-kit";
import { v_flex } from "gpui-base";
import { closeOverlay, focused, panes, props, run, theme } from "herdr";

// Herdr has no bottom placement: a huge offset clamps to the edge, and this transparent strip lifts the box off it.
const BOTTOM_GAP = 24;

export default class Broadcast extends View {
  init(_props, cx) {
    this.tab = focused()?.tab;
    this.handle = cx.focus_handle();
    this.handle.focus();
  }

  targets() {
    return panes().filter((p) => p.tab === this.tab && p.terminal);
  }

  press(e) {
    if (e.keystroke === "ctrl-\\") return closeOverlay(props().overlay);
    for (const { terminal } of this.targets()) run("terminal.send_key", { keys: e.keystroke, terminal });
  }

  render() {
    const t = theme();
    return v_flex()
      .id("broadcast")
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
          .child(div().text_color(t.blocked).child(`Broadcasting to ${this.targets().length} panes in this tab`))
          .child(div().text_color(t.muted).child("ctrl+\\ stops"))
      );
  }
}
