import { View, div, image } from "gpui-kit";
import { v_flex, h_flex } from "gpui-base";
import { checking, closeOverlay, openOverlay, props, run, setShared, settings, theme } from "herdr";

const DOT = { error: "blocked", warning: "working", success: "done", info: "accent" };
const WIDTH = 340, MARGIN = 10, TOP = 38; // TOP clears the 30px strip and its buttons.

// Herdr always puts its own notifications at the bottom right. Each one hands its content to a single window at the
// top right and closes. Module scope, because both kinds of copy need the list.
let toasts = [], stack = null, count = 0;

function show(toast) {
  const zoom = settings().zoom ?? 1;
  toasts.push({ ...toast, id: ++count, until: Date.now() + (toast.timeout ?? (toast.level === "error" ? 8000 : 5000)) });
  stack ??= openOverlay({
    mod: "my-toast", kind: "window", frame: "none", width: WIDTH, props: { stack: true },
    at: { x: globalThis.window.viewport_size().width - (WIDTH + MARGIN) * zoom, y: TOP * zoom },
  });
  setShared("toast.count", count); // Redraws the window when it is already open.
}

export default class Toast extends View {
  init(_props, cx) {
    if (checking()) return;
    const p = props() ?? {};
    if (!p.stack) {
      show(p);
      closeOverlay(p.overlay);
      return;
    }
    cx.timer.every(250, (cx) => {
      const left = toasts.filter((toast) => toast.until > Date.now());
      if (!left.length || left.length !== toasts.length) this.keep(left, cx);
    });
  }

  // A layout switch closes the window too.
  async close() {
    if (stack === props()?.overlay) { stack = null; toasts = []; }
  }

  keep(left, cx) {
    toasts = left;
    if (!left.length) {
      // Before it is gone, so a notification arriving meanwhile opens a new window.
      if (stack === props().overlay) stack = null;
      closeOverlay(props().overlay);
    }
    cx.notify();
  }

  card(p, t) {
    const login = /^([a-z0-9][a-z0-9_.-]{0,31}) needs login; run hc machine login \1$/.exec(p.body ?? "");
    const command = login ? `hc machine login ${login[1]}` : null;
    const text = (value) => p.fitHeight
      ? div().child(value)
      : div().truncate().child(typeof value === "string" ? value.split("\n", 1)[0] : value);
    return h_flex().id(`toast-${p.id}`).w_full().min_h(70).flex_none().px(18).py(12).gap(12).items_center()
      .bg(t.popover).border(1).border_color(t.border).rounded(8).shadow_md().cursor_pointer().hover((s) => s.bg(t.hover))
      .on_mouse_down("left", (_e, cx) => cx.stop_propagation())
      .on_click((_e, cx) => {
        if (p.action?.name) run(p.action.name, p.action.args ?? {});
        this.keep(toasts.filter((toast) => toast.id !== p.id), cx);
      })
      .child(p.icon ? image(p.icon).w(18).h(18).flex_none() : div().size(8).rounded(4).flex_none().bg(t[DOT[p.level] ?? "accent"]))
      .child(v_flex().flex_1().overflow_hidden()
        .child(text(login ? `${login[1]} needs a login: run` : p.title ?? "").font_semibold().text_size(13).text_color(t.foreground))
        .when(!login && Boolean(p.body), (el) => el.child(text(p.body).text_size(12).text_color(t.muted)))
        .when(Boolean(login), (el) => el.child(h_flex().gap(8).items_center()
          .child(div().flex_1().min_w(0).truncate().tooltip(command).text_size(12).text_color(t.muted).child(command))
          .child(div().id(`toast-login-${p.id}`).flex_none().px(6).py(3).rounded(4).bg(t.raised)
            .text_size(12).text_color(t.foreground).cursor_pointer().hover((s) => s.bg(t.hover))
            .on_click((_e, cx) => { cx.stop_propagation(); cx.write_to_clipboard(command); this.copied = p.id; cx.notify(); })
            .child(this.copied === p.id ? "Copied" : "Copy")))));
  }

  render() {
    if (!props()?.stack) return div();
    const t = theme();
    return v_flex().id("toasts").w_full().gap(8).children(toasts.map((toast) => this.card(toast, t)));
  }
}
