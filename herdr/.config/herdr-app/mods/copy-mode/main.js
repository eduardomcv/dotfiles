import { View, div } from "gpui-kit";
import { h_flex, v_flex } from "gpui-base";
import { checking, closeOverlay, focused, panes, props, run, terminalRows, terminals, theme } from "herdr";

const MODIFIER_KEYS = new Set(["shift", "control", "ctrl", "alt", "platform", "cmd", "function", "fn", "capslock"]);
const ARROWS = { left: "h", down: "j", up: "k", right: "l", home: "0", end: "$", pagedown: "ctrl-f", pageup: "ctrl-b" };
const SHIFTED = { "4": "$", "6": "^", "[": "{", "]": "}" };
const BOTTOM_GAP = 24;

const kind = (ch) => (!ch || /\s/.test(ch) ? 0 : /[\p{L}\p{N}_]/u.test(ch) ? 1 : 2);

// tmux-style copy mode with vi keys. Herdr has no cursor for this, so a one-cell selection stands in for it.
export default class CopyMode extends View {
  init(_props, cx) {
    this.handle = cx.focus_handle();
    this.handle.focus();
    this.terminal = focused()?.terminal;
    this.anchor = null;
    this.mode = "cell";
    if (checking() || !this.terminal) return;
    run("terminal.select", { terminal: this.terminal, at: "cursor" });
    // The selection only reads back once the command has been applied.
    cx.timer.after(40, (cx) => {
      const at = terminals().find((x) => x.address === this.terminal)?.selection?.end;
      this.cur = at ? { ...at } : { row: Math.max(0, this.total() - 1), col: 0 };
      this.want = this.cur.col;
      this.draw();
      cx.notify();
    });
  }

  total() {
    return terminalRows(this.terminal, 0, 1)?.total ?? 1;
  }

  // One entry per column; the second half of a wide character is "".
  line(row) {
    const out = [];
    for (const cell of terminalRows(this.terminal, row, 1)?.rows[0]?.cells ?? []) {
      out.push(cell.text || " ");
      if (cell.wide) out.push("");
    }
    return out;
  }

  last(row) {
    const cells = this.line(row);
    let i = cells.length - 1;
    while (i > 0 && (cells[i] === " " || cells[i] === "")) i--;
    return Math.max(0, i);
  }

  page() {
    return panes().find((p) => p.terminal === this.terminal)?.scroll?.len ?? 24;
  }

  toRow(row) {
    this.cur.row = Math.max(0, Math.min(this.total() - 1, row));
    this.cur.col = Math.min(this.want, this.last(this.cur.row));
  }

  toCol(col) {
    const to = Math.max(0, Math.min(this.last(this.cur.row), col));
    const half = this.line(this.cur.row)[to] === "";
    this.cur.col = this.want = half ? to + (to > this.cur.col ? 1 : -1) : to;
  }

  // The start (or end) of the next word in that direction, crossing lines.
  word(step, end) {
    const total = this.total();
    let { row, col } = this.cur;
    let cells = this.line(row);
    const kindAt = (i) => kind(cells[i] === "" ? cells[i - 1] : cells[i]);
    const from = kindAt(col);
    let left = !end && step > 0 ? from === 0 : true;
    for (let guard = 0; guard < 20000; guard++) {
      col += step;
      if (col < 0 || col >= cells.length) {
        if (row + step < 0 || row + step >= total) return;
        row += step;
        cells = this.line(row);
        col = step > 0 ? 0 : cells.length - 1;
        left = true;
        if (!cells.length) continue;
      }
      const here = kindAt(col);
      if (here !== from) left = true;
      if (!left || here === 0 || cells[col] === "") continue;
      const edge = !end ? col - 1 : cells[col + 1] === "" ? col + 2 : col + 1;
      if (kindAt(edge) === here && edge >= 0 && edge < cells.length) continue;
      this.cur = { row, col };
      this.want = col;
      return;
    }
  }

  paragraph(step) {
    const total = this.total();
    let row = this.cur.row + step;
    while (row > 0 && row < total - 1 && this.line(row).some((ch) => kind(ch))) row += step;
    this.want = 0;
    this.toRow(row);
  }

  draw() {
    const { terminal, cur, anchor, mode } = this;
    run("terminal.select", { terminal, at: anchor ?? cur, to: cur, mode: anchor ? mode : "cell" });
  }

  visual(mode) {
    if (this.anchor && this.mode === mode) this.anchor = null;
    else {
      this.anchor ??= { ...this.cur };
      this.mode = mode;
    }
  }

  leave() {
    closeOverlay(props().overlay);
  }

  // Here rather than in leave(): Herdr can close the popup too (Esc, a click beside it).
  async close() {
    if (checking() || !this.terminal) return;
    run("terminal.clear_selection", { terminal: this.terminal });
    if (!this.searching) run("terminal.scroll", { to: "bottom", terminal: this.terminal });
  }

  press(e, cx) {
    const m = e.modifiers;
    // What was typed, so symbols work on any keyboard layout.
    const typed = !m.control && /^\S$/.test(e.key_char ?? "") ? e.key_char : null;
    if (MODIFIER_KEYS.has(e.key) || m.platform || (m.alt && !typed)) return;
    const base = ARROWS[e.key] ?? e.key;
    const key = typed ?? (m.control ? `ctrl-${base}` : m.shift ? SHIFTED[base] ?? (base.length === 1 ? base.toUpperCase() : base) : base);
    if (key === "q" || key === "escape" || key === "ctrl-c") return this.leave();
    if (!this.cur) return;
    const { row, col } = this.cur;
    const page = this.page();
    if (key === "/" || key === "?") {
      this.searching = true;
      this.leave();
      return run("terminal.search");
    }
    if (key === "y" || key === "enter") {
      if (this.anchor) run("terminal.copy");
      return this.leave();
    }
    const moves = {
      h: () => this.toCol(col - 1),
      l: () => this.toCol(col + 1),
      j: () => this.toRow(row + 1),
      k: () => this.toRow(row - 1),
      "0": () => this.toCol(0),
      "^": () => this.toCol(Math.max(0, this.line(row).findIndex((ch) => kind(ch)))),
      "$": () => this.toCol(Infinity),
      w: () => this.word(1, false),
      b: () => this.word(-1, false),
      e: () => this.word(1, true),
      g: () => this.toRow(0),
      G: () => this.toRow(Infinity),
      "{": () => this.paragraph(-1),
      "}": () => this.paragraph(1),
      "ctrl-u": () => this.toRow(row - Math.floor(page / 2)),
      "ctrl-d": () => this.toRow(row + Math.floor(page / 2)),
      "ctrl-b": () => this.toRow(row - page),
      "ctrl-f": () => this.toRow(row + page),
      v: () => this.visual("cell"),
      V: () => this.visual("line"),
    };
    moves[key]?.();
    this.draw();
    cx.notify();
  }

  render() {
    const t = theme();
    const name = !this.anchor ? "Copy" : this.mode === "line" ? "Visual line" : "Visual";
    const hint = this.anchor ? "y copies, q leaves" : "v selects, / searches, q leaves";
    return v_flex().id("copy-mode").size_full().pb(BOTTOM_GAP).items_center()
      .track_focus(this.handle)
      .on_key_down((e, cx) => {
        cx.stop_propagation();
        this.press(e, cx);
      })
      .child(h_flex().h(32).gap(12).pr(12).items_center().bg(t.popover).border(1).border_color(t.border).text_size(13)
        .child(div().h_full().px(10).flex().items_center().bg(t.accent).text_color(t.accent_foreground).font_semibold().child(name))
        .child(div().text_color(t.muted).child(hint)));
  }
}
