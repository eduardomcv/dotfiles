import { View, div, svg } from "gpui-kit";
import { h_flex, ScrollHandle } from "gpui-base";
import { checking, layout, layoutOptions, nextCommand, openOverlay, panes, props, run, settings, spaces, theme, window } from "herdr";

// The three macOS window buttons and the gap after them, in unzoomed px.
const LIGHTS_WIDTH = 64;

const findNode = (node, id) =>
  node?.id === id ? node : (node?.children ?? []).reduce((found, child) => found ?? findNode(child, id), null);

// Drops the status glyph agents put in front of their title.
const clean = (title) => (title ?? "").replace(/^[^\p{L}\p{N}~/]+/u, "").trim();

function tabLabel(tab, all) {
  if (tab.named) return tab.name;
  const mine = all.filter((p) => p.tab === tab.id);
  const lead = mine.find((p) => p.program?.agent) ?? mine.find((p) => p.focused) ?? mine[0];
  if (lead?.program?.agent) {
    const title = clean(lead.title);
    if (title && title !== lead.terminal && !/^[~/]/.test(title)) return title;
  }
  if (lead?.program?.shell) return lead.cwd?.split("/").filter(Boolean).pop() ?? lead.program.name;
  return lead?.program?.name ?? "terminal";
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

const stop = (_e, cx) => cx.stop_propagation();

export default class BareLine extends View {
  init(_props, cx) {
    this.scroll = ScrollHandle.new();
    if (props()?.part !== "watch" || checking()) return;
    // keys.json: "bare-line.changes" and "bare-line.files".
    cx.spawn(async () => {
      for (;;) {
        const command = await nextCommand();
        if (command === "changes" || command === "files") togglePanel(command);
      }
    });
  }

  // The top strip. It also toggles the line, since a hidden block isn't started, so the line can't show itself.
  watch() {
    const all = spaces();
    const tabs = all.find((s) => s.active)?.tabs ?? [];
    const wanted = layoutOptions().line === "always" || all.length > 1 || tabs.length > 1 || tabs.some((x) => x.active && x.zoomed);
    const root = layout();
    const line = findNode(root, "line");
    if (line && !checking() && Boolean(line.hidden) === wanted) run(wanted ? "layout.show" : "layout.hide", { id: "line" });
    return this.bar(theme(), root);
  }

  bar(t, root) {
    const w = window();
    const lights = w?.platform === "macos" && !w.fullscreen ? (root?.traffic_lights?.[0] ?? 0) + LIGHTS_WIDTH : 0;
    const sidebar = findNode(root, "sidebar");
    const panel = shownPanel(root);
    const sidebarOpen = Boolean(sidebar) && !sidebar.hidden;
    return h_flex().size_full().pr(10).pl(Math.max(10, lights / (settings().zoom ?? 1))).items_center().justify_between()
      .child(this.toggle(t, "sidebar", "mods/workspace-chrome/sidebar.svg", "spaces and agents", sidebarOpen,
        () => run("layout.toggle", { id: "sidebar" })))
      .child(h_flex().gap(4)
        .child(this.toggle(t, "files", "mods/files/file.svg", "files", panel === "files", () => togglePanel("files")))
        .child(this.toggle(t, "changes", "mods/my-changes/changes.svg", "changes", panel === "changes", () => togglePanel("changes"))));
  }

  toggle(t, id, icon, name, open, action) {
    const label = `${open ? "Hide" : "Show"} ${name}`;
    return div().id(`toggle-${id}`).w(28).h(22).flex().flex_none().items_center().justify_center().rounded(4)
      .text_color(open ? t.accent : t.muted)
      .hover((s) => s.bg(t.hover).text_color(open ? t.accent : t.foreground))
      .accessibility_label(label).tooltip(label)
      .on_mouse_down("left", stop).on_click(action)
      .child(svg(icon).size(15));
  }

  tab(t, tab, space, all) {
    const status = tab.status;
    return h_flex().id(`tab-${tab.id}`).h_full().flex_none().gap(7).items_center()
      .text_color(tab.active ? t.foreground : t.muted)
      .hover((s) => s.text_color(t.foreground))
      .on_mouse_down("left", (e, cx) => {
        cx.stop_propagation();
        run(e.click_count === 2 ? "tab.rename" : "tab.select", { id: tab.id });
      })
      .on_mouse_down("middle", () => run("tab.close", { id: tab.id }))
      .on_mouse_down("right", (_e, cx) => {
        cx.stop_propagation();
        openOverlay({ mod: "menu", kind: "popup", width: 200, props: { tab: "tab", target: { id: tab.id, space: space.id } } });
      })
      .child(div().h(18).min_w(18).px(4).flex().flex_none().items_center().justify_center()
        .when(tab.active, (el) => el.bg(t.accent).text_color(t.accent_foreground).font_semibold())
        .child(String(tab.index)))
      .child(div().max_w(220).truncate().child(tabLabel(tab, all)))
      // The same marks as the sidebar's agents list.
      .when(status === "working", (el) => el.child(
        svg("mods/workspace-chrome/spinner.svg").size(12).flex_none().text_color(t.working).spin(900)))
      .when(status === "blocked", (el) => el.child(h_flex().h(18).px(6).flex_none().items_center().rounded(5)
        .bg(t.blocked + "26").text_color(t.blocked).text_size(10.5).font_semibold().child("Needs you")))
      .when(status === "done", (el) => el.child(div().size(6).flex_none().rounded(3).bg(t.done)));
  }

  render() {
    if (props()?.part === "watch") return this.watch();
    const t = theme();
    const all = spaces();
    const allPanes = panes();
    const space = all.find((s) => s.active);
    const tabs = space?.tabs ?? [];
    const active = tabs.findIndex((x) => x.active);
    if (tabs[active]?.id !== this.selected) {
      this.selected = tabs[active]?.id;
      if (active >= 0) this.scroll.scroll_to_item(active);
    }
    const zoomed = tabs[active]?.zoomed ? tabs[active] : null;

    return h_flex().id("bare-line").size_full().px(14).gap(20).items_center()
      .bg(t.background).text_size(settings().font_size ?? 14).text_color(t.muted)
      .when(all.length > 1 && Boolean(space), (el) => el.child(
        div().id("space").flex_none().max_w(200).truncate().text_color(t.accent)
          .on_mouse_down("left", stop)
          .on_click(() => run("mod.open", { name: "picker" }))
          .on_mouse_down("right", (_e, cx) => {
            cx.stop_propagation();
            openOverlay({ mod: "menu", kind: "popup", width: 216, props: { tab: "space", target: { id: space.id } } });
          })
          .child(space?.name ?? "")))
      .child(h_flex().id("tabs").flex_initial().min_w(0).h_full().gap(20).overflow_x_scroll().track_scroll(this.scroll)
        .children(tabs.map((tab) => this.tab(t, tab, space, allPanes))))
      .when(Boolean(zoomed), (el) => el.child(
        div().id("zoomed").flex_none().text_color(t.accent)
          .on_mouse_down("left", stop)
          .on_click(() => run("pane.zoom"))
          .child(`maximized, ${(zoomed?.panes ?? 1) - 1} hidden`)));
  }
}
