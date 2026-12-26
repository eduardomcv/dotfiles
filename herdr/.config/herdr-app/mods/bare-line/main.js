import { View, div, svg } from "gpui-kit";
import { h_flex, ScrollHandle } from "gpui-base";
import { agents, checking, layout, layoutOptions, openOverlay, panes, props, run, settings, spaces, theme, window } from "herdr";

const URGENCY = ["blocked", "done", "working"];
const SHOWN_ELSEWHERE = 2;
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

const stop = (_e, cx) => cx.stop_propagation();
const spinner = (t) => svg("mods/workspace-chrome/spinner.svg").size(11).flex_none().text_color(t.working).spin(900);

export default class BareLine extends View {
  init() {
    this.scroll = ScrollHandle.new();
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
    const panel = findNode(root, "panel");
    const sidebarOpen = Boolean(sidebar) && !sidebar.hidden;
    const changesOpen = Boolean(panel) && !panel.hidden && findNode(root, "panel-body")?.active === "changes";
    return h_flex().size_full().pr(10).pl(Math.max(10, lights / (settings().zoom ?? 1))).items_center().justify_between()
      .child(this.toggle(t, "sidebar", "mods/workspace-chrome/sidebar.svg", "spaces and agents", sidebarOpen,
        () => run("layout.toggle", { id: "sidebar" })))
      .child(this.toggle(t, "changes", "mods/my-changes/changes.svg", "changes", changesOpen, () => {
        if (changesOpen) return run("layout.hide", { id: "panel" });
        run("layout.select", { stack: "panel-body", child: "changes" });
        run("layout.show", { id: "panel" });
      }));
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
    const fill = status === "blocked" ? t.blocked : tab.active ? t.accent : null;
    const number = status === "done" ? t.done : t.muted;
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
        .text_color(fill ? t.accent_foreground : number)
        .when(Boolean(fill), (el) => el.bg(fill).font_semibold())
        .child(String(tab.index)))
      .child(div().max_w(220).truncate().child(tabLabel(tab, all)))
      .when(status === "working", (el) => el.child(spinner(t)))
      .when(status === "blocked", (el) => el.child(div().flex_none().text_color(t.blocked).child("needs you")))
      .when(status === "done", (el) => el.child(div().flex_none().text_color(t.done).child("finished")));
  }

  // Agents in other spaces: tabs already carry the status of the ones in this space.
  elsewhere(t, agent) {
    const blocked = agent.status === "blocked";
    return h_flex().id(`agent-${agent.address}`).h(18).px(blocked ? 6 : 0).gap(7).flex_none().items_center()
      .text_color(blocked ? t.accent_foreground : t.muted)
      .when(blocked, (el) => el.bg(t.blocked).font_semibold())
      .when(!blocked, (el) => el.hover((s) => s.text_color(t.foreground)))
      .on_mouse_down("left", stop)
      .on_click(() => run("agent.focus", { terminal: agent.address }))
      .child(div().max_w(180).truncate().child(agent.space_name))
      .when(agent.status === "working", (el) => el.child(spinner(t)))
      .when(blocked, (el) => el.child("needs you"))
      .when(agent.status === "done", (el) => el.child(div().text_color(t.done).child("finished")));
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
    const others = agents()
      .filter((a) => a.space !== space?.id && URGENCY.includes(a.status))
      .sort((a, b) => URGENCY.indexOf(a.status) - URGENCY.indexOf(b.status));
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
          .child(`maximized, ${(zoomed?.panes ?? 1) - 1} hidden`)))
      .children(others.slice(0, SHOWN_ELSEWHERE).map((a) => this.elsewhere(t, a)))
      .when(others.length > SHOWN_ELSEWHERE, (el) => el.child(
        div().id("more").flex_none().on_mouse_down("left", stop)
          .on_click(() => run("mod.open", { name: "picker" }))
          .child(`+${others.length - SHOWN_ELSEWHERE}`)));
  }
}
