import { View, div, svg, image, PathBuilder, Background } from "gpui-kit";
import { h_flex, ScrollHandle } from "gpui-base";
import { agents, checking, exec, focused, home, layout, nextCommand, openOverlay, panes, props, run, setShared, settings, shared, spaces, theme, window } from "herdr";

// The three macOS window buttons and the gap after them, in unzoomed px.
const LIGHTS_WIDTH = 64;
const TAB_GAP = 4;

const findNode = (node, id) =>
  node?.id === id ? node : (node?.children ?? []).reduce((found, child) => found ?? findNode(child, id), null);

// Drops the status glyph agents put in front of their title.
const clean = (title) => (title ?? "").replace(/^[^\p{L}\p{N}~/]+/u, "").trim();

function leadPane(tab, all) {
  const mine = all.filter((p) => p.tab === tab.id);
  return mine.find((p) => p.program?.agent) ?? mine.find((p) => p.focused) ?? mine[0];
}

function tabLabel(tab, lead) {
  if (tab.named) return tab.name;
  if (lead?.program?.agent) {
    const title = clean(lead.title);
    if (title && title !== lead.terminal && !/^[~/]/.test(title)) return title;
  }
  if (lead?.program?.shell) return lead.cwd?.split("/").filter(Boolean).pop() ?? lead.program.name;
  return lead?.program?.name ?? "terminal";
}

function tabTooltip(label, lead) {
  const title = clean(lead?.title);
  const cwd = lead?.cwd?.replace(home(), "~");
  return [...new Set([label, title, cwd, lead?.branch])].filter(Boolean).join(" · ");
}

const shownPanel = (root) => {
  const panel = findNode(root, "panel");
  return panel && !panel.hidden ? findNode(root, "panel-body")?.active : null;
};

function togglePanel(child) {
  if (shownPanel(layout()) === child) return run("layout.hide", { id: "panel" });
  run("layout.select", { stack: "panel-body", child });
  run("layout.show", { id: "panel" });
}

// The folder my-changes shows: the focused terminal's, on its machine.
function location() {
  const space = spaces().find((s) => s.active), f = focused();
  const pane = f?.pane ? panes().find((p) => p.pane === f.pane) : null;
  const on = f?.pane === null ? (f.terminal?.includes("/") ? f.terminal.split("/")[0] : null) : space?.machine ?? null;
  return { cwd: pane?.cwd || f?.cwd || space?.folder, on };
}

const stop = (_e, cx) => cx.stop_propagation();

export default class BareLine extends View {
  init(_props, cx) {
    this.scroll = ScrollHandle.new();
    this.widths = new Map();
    this.hidden = { left: [], right: [] };
    this.pressed = this.over = this.hovered = null;
    this.follow = true; // keep the active tab in view, until the person scrolls away
    if (props()?.part !== "tabs" || checking()) return;
    // keys.json: "bare-line.changes" and "bare-line.files".
    cx.spawn(async () => {
      for (;;) {
        const command = await nextCommand();
        if (command === "changes" || command === "files") togglePanel(command);
      }
    });
    cx.timer.every(500, (cx) => this.checkChanges(cx));
  }

  // my-changes only runs once the panel has been opened, so the badge needs its own look at the repo.
  checkChanges(cx) {
    if (window()?.active === false) return;
    const { cwd, on } = location(), key = JSON.stringify([on, cwd]);
    if (this.scan?.key === key && (this.scan.running || Date.now() < this.scan.next)) return;
    const scan = this.scan = { key, running: true };
    cx.spawn(async () => {
      const started = Date.now();
      const args = ["--no-optional-locks", "-c", "core.fsmonitor=false", "status", "--porcelain", "--no-renames", "--untracked-files=normal"];
      const result = cwd ? await exec("git", args, { cwd, on }).catch(() => null) : null;
      scan.running = false;
      // Slow repos are looked at less often.
      scan.next = Date.now() + Math.max(3000, 10 * (Date.now() - started));
      if (this.scan !== scan) return;
      const dirty = result?.code === 0 && result.stdout !== "";
      if (shared("changes.dirty") !== dirty) setShared("changes.dirty", dirty);
    });
  }

  toggle(t, id, icon, name, open, action, badge = null) {
    const label = `${open ? "Hide" : "Show"} ${name}`;
    return div().id(`toggle-${id}`).relative().w(28).h(22).flex().flex_none().items_center().justify_center().rounded(4)
      .text_color(open ? t.accent : t.muted)
      .hover((s) => s.bg(t.hover).text_color(open ? t.accent : t.foreground))
      .accessibility_label(label).tooltip(label)
      .on_mouse_down("left", stop).on_click(action)
      .child(svg(icon).size(15))
      .when(Boolean(badge), (el) => el.child(div().absolute().top(2).right(3).size(6).rounded_full().bg(badge)));
  }

  // Beside the window buttons, so it stays put when the sidebar opens under it.
  sidebarToggle(t, root, open) {
    const w = window();
    const lights = w?.platform === "macos" && !w.fullscreen ? (root?.traffic_lights?.[0] ?? 0) + LIGHTS_WIDTH : 0;
    // The open sidebar lists the agents itself, and those in the shown tab are already in view.
    const shownTab = spaces().find((s) => s.active)?.tabs.find((x) => x.active)?.id;
    const waiting = open ? 0 : agents().filter((a) => a.status === "blocked" && a.tab !== shownTab).length;
    const name = waiting ? `spaces and agents (${waiting} need${waiting === 1 ? "s" : ""} you)` : "spaces and agents";
    return div().flex_none().pl(Math.max(10, lights / (settings().zoom ?? 1)))
      .child(this.toggle(t, "sidebar", "mods/workspace-chrome/sidebar.svg", name, open,
        () => run("layout.toggle", { id: "sidebar" }), waiting ? t.blocked : null));
  }

  // The scroll position only settles after layout, so look a moment later.
  measure(cx) {
    if (this.measuring) return;
    this.measuring = cx.timer.after(30, (cx) => {
      this.measuring = null;
      const next = this.outOfView();
      if (`${next.left}|${next.right}` === `${this.hidden.left}|${this.hidden.right}`) return;
      this.hidden = next;
      cx.notify();
    });
  }

  outOfView() {
    const start = this.scroll.offset().x;
    const end = start + this.scroll.viewport_size().width;
    const left = [], right = [];
    if (end <= start) return { left, right };
    let x = 0;
    for (const id of this.order ?? []) {
      const width = this.widths.get(id) ?? 0;
      if (x < start - 1) left.push(id);
      else if (x + width > end + 1) right.push(id);
      x += width + TAB_GAP;
    }
    return { left, right };
  }

  cancelDrag(cx) {
    if (this.pressed === null) return;
    this.pressed = this.over = null;
    cx.notify();
  }

  // One slot for the number, the agent's status or the program, so tabs keep their width.
  mark(t, tab, program, numbers) {
    const slot = h_flex().size(16).flex_none().items_center().justify_center();
    if (numbers) return slot.text_color(t.accent).font_semibold().child(String(tab.index));
    // The same marks as the sidebar's compact agents list.
    if (tab.status === "working") return slot.child(svg("mods/workspace-chrome/spinner.svg").size(12).text_color(t.working).spin(900));
    if (tab.status === "blocked") return slot.rounded(5).bg(t.blocked + "26").text_color(t.blocked).text_size(10.5).font_semibold().child("!");
    if (tab.status === "done") return slot.child(div().size(7).rounded_full().bg(t.done));
    if (!program?.icon) return slot.child(svg("mods/workspace-chrome/terminal.svg").size(14));
    return slot.child(program.tint ? svg(program.icon).size(14) : image(program.icon).size(14).opacity(tab.active ? 1 : 0.7));
  }

  tab(t, tab, at, tabs, space, all, numbers) {
    const lead = leadPane(tab, all);
    const label = tabLabel(tab, lead);
    const hovered = this.hovered === tab.id;
    const from = tabs.findIndex((x) => x.id === this.pressed);
    const target = from >= 0 && from !== at && this.over === tab.id;
    const zoomed = tab.zoomed ? all.find((p) => p.tab === tab.id && p.zoomed) : null;
    return h_flex().id(`tab-${tab.id}`).relative().h(24).pl(7).pr(5).gap(6).flex_none().items_center().rounded(6)
      .text_color(tab.active ? t.foreground : t.muted)
      .when(tab.active, (el) => el.bg(t.selected))
      .when(!tab.active, (el) => el.hover((s) => s.bg(t.hover).text_color(t.foreground)))
      .when(from === at && this.over !== tab.id, (el) => el.opacity(0.5))
      .tooltip(tabTooltip(label, lead))
      .on_size_change(({ width }, cx) => {
        this.widths.set(tab.id, width / (settings().zoom ?? 1));
        this.measure(cx);
      })
      .on_hover((over, cx) => {
        if (over) this.hovered = tab.id;
        else if (this.hovered === tab.id) this.hovered = null;
        cx.notify();
      })
      .on_mouse_down("left", (e, cx) => {
        cx.stop_propagation();
        if (e.click_count === 2) return run("tab.rename", { id: tab.id });
        this.pressed = this.over = tab.id;
        run("tab.select", { id: tab.id });
      })
      .on_mouse_move((_e, cx) => {
        if (this.pressed === null || this.over === tab.id) return;
        this.over = tab.id;
        cx.notify();
      })
      .on_mouse_up("left", (_e, cx) => {
        if (target) run("tab.move", { id: this.pressed, index: at + 1 });
        this.cancelDrag(cx);
      })
      .on_mouse_down("middle", () => run("tab.close", { id: tab.id }))
      .on_mouse_down("right", (_e, cx) => {
        cx.stop_propagation();
        openOverlay({ mod: "menu", kind: "popup", width: 200, props: { tab: "tab", target: { id: tab.id, space: space.id } } });
      })
      .child(this.mark(t, tab, lead?.program, numbers))
      .child(div().max_w(200).truncate().child(label))
      .when(Boolean(zoomed), (el) => el.child(
        div().id(`zoom-${tab.id}`).flex_none().text_color(t.accent)
          .accessibility_label("Restore panes").tooltip("Restore panes")
          .on_mouse_down("left", stop).on_click(() => run("pane.zoom", { pane: zoomed.pane }))
          .child(svg("mods/pane/unzoom.svg").size(12))))
      .child(h_flex().size(16).flex_none().items_center().justify_center()
        .when(!hovered && tab.panes > 1, (el) => el.text_size(11).text_color(t.dim).child(String(tab.panes)))
        .when(hovered, (el) => el.child(
          div().id(`close-${tab.id}`).size(16).flex().items_center().justify_center().rounded(4).text_color(t.muted)
            .hover((s) => s.bg(t.hover).text_color(t.foreground))
            .accessibility_label("Close tab").tooltip("Close tab")
            .on_mouse_down("left", stop).on_click(() => run("tab.close", { id: tab.id }))
            .child(svg("mods/pane/close.svg").size(11)))))
      .when(target, (el) => el.child(div().absolute().top(3).bottom(3).w(2).bg(t.accent)
        .when(from < at, (line) => line.right(0)).when(from > at, (line) => line.left(0))));
  }

  // How many tabs are out of view on that side. The list it opens is the popup of my-tabs.
  more(t, side, ids) {
    if (!ids.length) return div().px(5).text_size(12).text_color(t.dim).opacity(0.5).child(side === "left" ? "‹" : "›");
    const label = `${ids.length} more tab${ids.length === 1 ? "" : "s"}`;
    return div().id(`more-${side}`).flex_none().px(5).h(22).flex().items_center().rounded(4).text_size(12)
      .hover((s) => s.bg(t.hover).text_color(t.foreground)).accessibility_label(label).tooltip(label)
      .on_mouse_down("left", stop)
      .on_click(() => openOverlay({ mod: "my-tabs", kind: "popup", width: 220, height: Math.min(310, ids.length * 31 + 10), props: { hidden: ids } }))
      .child(side === "left" ? `‹ ${ids.length}` : `${ids.length} ›`);
  }

  fade(t, side) {
    const rect = PathBuilder.fill().move_to("0%", "0%").line_to("100%", "0%").line_to("100%", "100%").line_to("0%", "100%").close().build();
    const paint = Background.linear_gradient(side === "left" ? 270 : 90, `${t.background}00`, t.background);
    return div().absolute().top(0).h_full().w(28).when(side === "left", (el) => el.left(0)).when(side === "right", (el) => el.right(0))
      .child(globalThis.window.paint_path(rect, paint).absolute().top(0).left(0).size_full());
  }

  // Shared by both views of the panel. The details come from my-changes and my-files, which draw the rest.
  panelHeader(t, view) {
    const { files = 0, add = 0, del = 0 } = shared("changes.summary") ?? {};
    return h_flex().size_full().min_w(0).pl(14).pr(10).gap(8).items_center().text_size(12.5).text_color(t.foreground)
      .child(div().flex_none().font_medium().child(view === "files" ? "Files" : "Changes"))
      .child(div().flex_1())
      .when(view === "changes", (el) => el
        .child(div().flex_none().text_size(11).text_color(t.dim).child(`${files} file${files === 1 ? "" : "s"}`))
        .child(div().flex_none().text_size(11).text_color(t.ansi2).child(`+${add}`))
        .child(div().flex_none().text_size(11).text_color(t.ansi1).child(`−${del}`)))
      .when(view === "files", (el) => el.child(div().min_w(0).truncate().text_size(11).text_color(t.dim).child(shared("files.root") ?? "")))
      .child(this.panelToggles(t, view));
  }

  // The same buttons in the same place whether the panel is open or not.
  panelToggles(t, view) {
    const dirty = shared("changes.dirty") === true;
    return h_flex().flex_none().gap(2)
      .child(this.toggle(t, "files", "mods/files/folder.svg", "files", view === "files", () => togglePanel("files")))
      .child(this.toggle(t, "changes", "mods/my-changes/changes.svg", dirty ? "uncommitted changes" : "changes", view === "changes",
        () => togglePanel("changes"), dirty && view !== "changes" ? t.accent : null));
  }

  render(cx) {
    const t = theme();
    const root = layout();
    if (props()?.part === "sidebar") return h_flex().size_full().items_center().child(this.sidebarToggle(t, root, true));
    if (props()?.part === "panel") return this.panelHeader(t, findNode(root, "panel-body")?.active);

    const all = spaces();
    const allPanes = panes();
    const space = all.find((s) => s.active);
    const tabs = space?.tabs ?? [];
    const active = tabs.findIndex((x) => x.active);
    // A lone tab says nothing the terminal doesn't, unless panes are hidden behind a zoom.
    const shown = tabs.length > 1 || tabs[active]?.zoomed ? tabs : [];
    const sidebar = findNode(root, "sidebar");
    const sidebarOpen = Boolean(sidebar) && !sidebar.hidden;
    const panel = shownPanel(root);

    this.order = shown.map((x) => x.id);
    const ids = new Set(this.order);
    for (const id of this.widths.keys()) if (!ids.has(id)) this.widths.delete(id);
    const shape = `${this.order}|${tabs[active]?.id}`;
    if (shape !== this.shape) {
      this.shape = shape;
      this.follow = true;
      if (shown.length) this.scroll.scroll_to_item(active);
      this.measure(cx);
    }
    const left = this.hidden.left.filter((id) => ids.has(id));
    const right = this.hidden.right.filter((id) => ids.has(id));
    const overflows = left.length + right.length > 0;
    const numbers = shared("prefix.open") === true;

    // 9, not 10: the 1px badge block sits after the strip, and the buttons must line up with those in panelHeader.
    return h_flex().id("bare-line").size_full().min_w(0).pr(9).gap(8).items_center().text_size(13).text_color(t.muted)
      .on_window_mouse_move((e, cx) => {
        if (e.pressed_button !== "left") this.cancelDrag(cx);
      })
      .when(!sidebarOpen, (el) => el.child(this.sidebarToggle(t, root, false)))
      .when(sidebarOpen, (el) => el.pl(10))
      // The open sidebar already marks the space.
      .when(!sidebarOpen && all.length > 1 && Boolean(space), (el) => el.child(
        div().id("space").flex_none().max_w(200).truncate().text_color(t.accent)
          .on_mouse_down("left", stop)
          .on_click(() => run("mod.open", { name: "picker" }))
          .on_mouse_down("right", (_e, cx) => {
            cx.stop_propagation();
            openOverlay({ mod: "my-sidebar", kind: "popup", width: 216, height: 260, props: { menu: "space", space: space.id } });
          })
          .child(space?.name ?? "")))
      // Both slots stay while anything is out of view: the tabs don't move as the counts change during a scroll.
      .when(overflows, (el) => el.child(h_flex().w(34).flex_none().justify_center().child(this.more(t, "left", left))))
      .child(div().relative().flex_initial().min_w(0).h_full()
        .child(h_flex().id("tabs").h_full().gap(TAB_GAP).items_center().overflow_x_scroll().track_scroll(this.scroll)
          .on_size_change((_size, cx) => {
            if (shown.length && this.follow) this.scroll.scroll_to_item(active);
            this.measure(cx);
          })
          .on_scroll_wheel((_e, cx) => {
            this.follow = false;
            this.measure(cx);
          })
          .children(shown.map((tab, at) => this.tab(t, tab, at, tabs, space, allPanes, numbers))))
        .when(left.length > 0, (el) => el.child(this.fade(t, "left")))
        .when(right.length > 0, (el) => el.child(this.fade(t, "right"))))
      .when(overflows, (el) => el.child(h_flex().w(34).flex_none().justify_center().child(this.more(t, "right", right))))
      .child(div().flex_1())
      // While open, the panel's own header has the buttons.
      .when(!panel, (el) => el.child(this.panelToggles(t, null)));
  }
}
