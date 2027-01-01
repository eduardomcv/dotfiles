import { View, div } from "gpui-kit";
import { h_flex, v_flex } from "gpui-base";
import { agents, checking, closeOverlay, focused, layout, notify, openOverlay, panes, props, run, setShared, theme } from "herdr";

const sendKey = (keys) => (terminal) => run("terminal.send_key", { keys, terminal });
const command = (name, args = {}) => () => run(name, args);
const resizeMode = () =>
  openOverlay({ mod: "resize", kind: "popup", at: "top", offset: 10000, width: 300, height: 88, frame: "none" });

const openWorktree = () =>
  openOverlay({ mod: "offstage-worktree", kind: "dialog", width: 560, height: 480, props: { space: focused()?.space, action: "open" } });

const findNode = (node, id) =>
  node?.id === id ? node : (node?.children ?? []).reduce((found, child) => found ?? findNode(child, id), null);
const togglePanel = (child) => () => {
  const root = layout();
  const panel = findNode(root, "panel");
  if (panel && !panel.hidden && findNode(root, "panel-body")?.active === child) {
    run("layout.hide", { id: "panel" });
  } else {
    run("layout.select", { stack: "panel-body", child });
    run("layout.show", { id: "panel" });
  }
};

const URGENCY = ["blocked", "done", "working", "idle"];
const urgentAgent = () => {
  const [agent] = agents()
    .filter((a) => !a.focused)
    .sort((a, b) => URGENCY.indexOf(a.status) - URGENCY.indexOf(b.status));
  if (agent) run("agent.focus", { terminal: agent.address });
};

// Herdr ignores a zoom on a lone pane without saying so.
const zoom = () => {
  if (panes().filter((p) => p.tab === focused()?.tab).length > 1) run("pane.zoom");
  else notify({ title: "Nothing to maximize", body: "This tab has only one pane.", timeout: 2500 });
};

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
  "shift-h": command("pane.swap", { direction: "left" }),
  "shift-j": command("pane.swap", { direction: "down" }),
  "shift-k": command("pane.swap", { direction: "up" }),
  "shift-l": command("pane.swap", { direction: "right" }),
  "z": zoom,
  "shift-s": command("mod.open", { name: "picker" }),
  "w": command("mod.open", { name: "offstage-worktree" }),
  "shift-w": openWorktree,
  "i": urgentAgent,
  "shift-n": command("agent.next"),
  "shift-p": command("agent.prev"),
  "shift-a": (terminal) => run("terminal.select_all", { terminal }),
  "[": command("mod.open", { name: "copy-mode" }),
  "shift-r": resizeMode,
  "b": () => openOverlay({ mod: "broadcast", kind: "popup", at: "top", offset: 10000, width: 420, height: 88, frame: "none" }),
  "f": togglePanel("files"),
  "g": togglePanel("changes"),
  "o": command("offstage-strip.browser"),
  "shift-o": command("offstage-strip.system-browser"),
  "a": sendKey("ctrl-a"),
  "ctrl-a": sendKey("ctrl-a"),
  "ctrl-l": sendKey("ctrl-l"),
  "?": command("app.help"),
  "shift-/": command("app.help"),
  "shift-?": command("app.help"),
};
for (let i = 1; i <= 10; i++) ACTIONS[String(i % 10)] = command("tab.select", { index: i });
for (let i = 1; i <= 9; i++) ACTIONS[`alt-${i}`] = command("space.select", { index: i });

const HINTS = [
  [["c", "new tab"], ["n / p", "next / prev tab"], ["1-0", "go to tab"], ["r", "rename tab"], ["⇧←→", "move tab"], ["⇧x", "close tab"], ["⇧s", "find space"], ["alt+1-9", "go to space"], ["w / ⇧w", "new / open worktree"]],
  [["s", "split down"], ["v", "split right"], ["hjkl", "focus pane"], ["⇧hjkl", "swap pane"], ["⇧r", "resize mode"], ["x", "close pane"], ["z", "maximize pane"], ["f / g", "files / changes"], ["o / ⇧o", "browser / open page outside"]],
  [["[", "copy mode"], ["i", "agent needing you"], ["⇧np", "next / prev agent"], ["⇧a", "select all"], ["a", "send ctrl+a"], ["⌃l", "clear screen"], ["b", "broadcast"], ["?", "all keys"], ["esc", "cancel"]],
];

const MODIFIER_KEYS = new Set(["shift", "control", "ctrl", "alt", "platform", "cmd", "function", "fn", "capslock"]);

// Herdr has no bottom placement: a huge offset clamps to the edge, and this transparent strip lifts the box off it.
const BOTTOM_GAP = 24;
const HINT_DELAY = 500;

export default class Prefix extends View {
  init(_props, cx) {
    this.terminal = focused()?.terminal;
    this.handle = cx.focus_handle();
    this.handle.focus();
    this.hints = checking();
    // Offstage's tabs show their numbers while this is open.
    if (!checking()) setShared("prefix.open", true);
    cx.timer.after(HINT_DELAY, (cx) => {
      this.hints = true;
      cx.notify();
    });
  }

  async close() {
    setShared("prefix.open", false);
  }

  press(e) {
    if (e.is_held || MODIFIER_KEYS.has(e.key)) return;
    const m = e.modifiers;
    const chord = [m.control && "ctrl", m.alt && "alt", m.platform && "cmd", m.shift && "shift", e.key].filter(Boolean).join("-");
    closeOverlay(props().overlay);
    (ACTIONS[chord] ?? ACTIONS[e.key_char])?.(this.terminal);
  }

  render() {
    const t = theme();
    return v_flex()
      .id("prefix")
      .track_focus(this.handle)
      .on_key_down((e, cx) => {
        cx.stop_propagation();
        this.press(e);
      })
      .size_full()
      .pb(BOTTOM_GAP)
      .when(!this.hints, (el) => el.justify_end().items_center().child(
        div().px(10).py(6).bg(t.accent).text_color(t.accent_foreground).text_size(13).font_semibold().child("ctrl+a")))
      .when(this.hints, (el) => el.child(
        h_flex()
          .flex_1()
          .items_start()
          .p(16)
          .gap(16)
          .bg(t.popover)
          .border(1).border_color(t.border).rounded(8).shadow_md()
          .text_size(12)
          .children(
            HINTS.map((column) =>
              v_flex().flex_1().gap(8).children(
                column.map(([keys, label]) =>
                  h_flex().gap(8)
                    .child(div().w(52).text_color(t.accent).child(keys))
                    .child(div().text_color(t.muted).child(label))))),
          ),
      ));
  }
}
