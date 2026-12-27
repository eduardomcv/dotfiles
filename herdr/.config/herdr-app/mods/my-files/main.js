import { View, div, svg } from "gpui-kit";
import { v_flex, h_flex, InputState, Input, Scrollbar, ScrollHandle, VirtualListScrollHandle, v_virtual_list, h_resizable, resizable_panel } from "gpui-base";
import { spaces, panes, focused, exec, readTextFile, watchFolder, theme, settings, window, checking, run, notify, shared, setShared } from "herdr";

// The panels share data in one VM, but their host tasks belong to separate copies.
const scans = globalThis[Symbol.for("herdr.repoStatus.v2")] ??= new Map();

async function repoStatus(root, on, { after, visiting, urgent, allowInactive }, cx, current) {
  const repo = JSON.stringify([on, root]), now = Date.now();
  for (const [key, scan] of scans) {
    if (scan.pollAt <= now || (!scan.pollAt && scan.task.is_done())) scans.delete(key);
  }
  while (current()) {
    let scan = scans.get(repo);
    const pending = scan && !scan.pollAt && !scan.task.is_done();
    const reusable = scan?.status?.code === 0 && Date.now() < scan.pollAt
      && (scan.started >= after || (!urgent && Date.now() < scan.watchAt));
    if (!reusable && (!pending || (visiting && scan.started !== undefined && scan.started < after))) {
      if (!allowInactive && window()?.active === false) return null;
      const next = {};
      next.task = cx.spawn(async cx => {
        await cx.sleep(25); // Let both listeners for a watch batch join before starting Git.
        if (!allowInactive && window()?.active === false) return;
        next.started = Date.now();
        try {
          next.status = await exec("git", ["--no-optional-locks", "-c", "core.fsmonitor=false", "status", "--porcelain=v1", "-z", "--no-renames", "--untracked-files=all"], { cwd: root, on });
        } catch (error) {
          next.error = error;
        } finally {
          const finished = Date.now(), duration = finished - next.started;
          const delay = duration < 500 ? 0 : Math.min(60000, 5 * duration);
          next.watchAt = finished + delay;
          next.pollAt = finished + Math.max(10000, delay);
          if (next.status?.code !== 0 && scans.get(repo) === next) scans.delete(repo);
        }
      });
      scans.set(repo, next);
      scan = next;
    }
    // Resume through our own host task, so another copy's close cannot cancel our follow-up work.
    while (current() && !scan.pollAt && !scan.task.is_done()) await cx.sleep(50);
    if (!current()) return null;
    if (!scan.pollAt) continue; // The scanning copy closed or reloaded.
    return scan;
  }
  return null;
}

function location() {
  const space = spaces().find((s) => s.active), f = focused();
  const pane = f?.pane ? panes().find(p => p.pane === f.pane) : null;
  const on = f?.pane === null ? (f.terminal?.includes("/") ? f.terminal.split("/")[0] : null) : space?.machine ?? null;
  return { cwd: pane?.cwd || f?.cwd || space?.folder, on };
}
const key = () => JSON.stringify(location());
const base = (root) => root.endsWith("/") ? root : root + "/";
const under = (root, path) => path ? base(root) + path : root;
const inside = (root, path) => path.startsWith(base(root)) ? path.slice(base(root).length) : null;
const parents = (path) => path.split("/").slice(0, -1).map((_, i, parts) => parts.slice(0, i + 1).join("/"));

const wideGlyph = /[\p{Ideographic}\p{Emoji_Presentation}\p{Extended_Pictographic}\u1100-\u115f\u2e80-\ua4cf\uac00-\ud7a3\ufe10-\ufe19\ufe30-\ufe6f\uff01-\uff60\uffe0-\uffe6]/gu;

// Keep room for spacing marks and give wide glyphs at least two columns.
function displayColumns(text) {
  let columns = text.length;
  for (const glyph of text.match(wideGlyph) ?? []) {
    if (glyph.length === 1) columns++;
  }
  return columns;
}

// The same metrics as the diffs of my-changes.
const rowHeight = size => Math.ceil(size * 1.8), charWidth = size => size * 0.64;

// Text draws a tab as nothing: pad each to the next 4-column stop.
const untab = (text) => text.replace(/[^\t]*\t/g, (s) => s.slice(0, -1).padEnd((s.length - 1) - (s.length - 1) % 4 + 4));

// bat's output as [{ text, spans: [{ text, color }] }], one per line.
function parseAnsi(output) {
  let color = null;
  return output.replace(/\n$/, "").split("\n").map(line => {
    const spans = [];
    let text = "";
    line.split(/\x1b\[([\d;]*)m/).forEach((part, i) => {
      if (i % 2) {
        const rgb = /^38;2;(\d+);(\d+);(\d+)$/.exec(part);
        color = rgb ? "#" + rgb.slice(1).map(n => Number(n).toString(16).padStart(2, "0")).join("") : part === "" || part === "0" ? null : color;
      } else if (part) {
        text += part;
        const last = spans.at(-1);
        // Whitespace has no visible color: joining it keeps the element count down.
        if (last && (last.color === color || !part.trim())) last.text += part;
        else spans.push({ text: part, color });
      }
    });
    return { text, spans };
  });
}

// Tab stops depend on the whole line, so they are padded across spans.
function untabSpans(spans) {
  let column = 0;
  return spans.map(({ text, color }) => {
    let out = "";
    for (const char of text) {
      const cell = char === "\t" ? " ".repeat(4 - column % 4) : char;
      out += cell; column += cell.length;
    }
    return { text: out, color };
  });
}

const SPLIT_MIN = 560, LIST_WIDTH = 260, TREE_ROW = 28;
const PER_FOLDER = 500, TOTAL = 5000, MAX_TREES = 20, MAX_MATCHES = 200;
const MAX_CHARS = 400000, MAX_LINE = 4000, MAX_SPANS = 200, MAX_PAINTED = 5000;

const PAINT = `COLORTERM=truecolor exec bat --no-config --color=always --style=plain --paging=never --wrap=never --tabs=0 --line-range=:${MAX_PAINTED} --theme="$1" -- "$2"`;
const LIST = 'n=0; for p in "$1"/* "$1"/.[!.]* "$1"/..?*; do [ -e "$p" ] || [ -L "$p" ] || continue; name=${p##*/}; [ "$name" = .git ] && continue; if [ -d "$p" ]; then kind=d; else kind=f; fi; printf "%s\\0%s\\0" "$kind" "$name"; n=$((n+1)); [ "$n" -gt 500 ] && break; done; test -d "$1"';

async function directory(path, on) {
  const r = await exec("sh", ["-c", LIST, "files", path], { on });
  if (r.code !== 0) throw new Error(r.stderr || "Cannot list this folder");
  const fields = r.stdout.split("\0"), out = [];
  for (let i = 0; i + 1 < fields.length; i += 2) out.push({ name: fields[i + 1], dir: fields[i] === "d" });
  return out;
}

function fileRows(text) {
  return text.replace(/\n$/, "").split("\n").map((line) => {
    const bare = line.replace(/\r$/, "");
    return { text: untab(bare.length > MAX_LINE ? bare.slice(0, MAX_LINE) + "… (line truncated)" : bare) || " " };
  });
}

export default class Files extends View {
  init(_props, cx) {
    this.trees = new Map(); // one per repo (or folder outside one), so coming back finds it as it was
    this.tree = null; this.rows = []; this.longest = 0; this.message = null;
    this.width = 0; this.listWidth = Number(localStorage.getItem("list.width")) || LIST_WIDTH;
    this.treeScroll = ScrollHandle.new(); this.scroll = VirtualListScrollHandle.new();
    this.filter = "";
    this.input = InputState.new({ placeholder: "Filter files" });
    this.input.on("change", (_e, cx) => {
      this.filter = this.input.value().trim().toLowerCase();
      if (this.filter && this.tree && !this.tree.names) this.listNames(this.tree, cx);
      cx.notify();
    });
    this.input.on("submit", (_e, cx) => {
      const first = this.filter && this.matches()[0];
      if (first) this.open(under(this.tree.root, first.path), null, cx);
    });
    this.input.on("focus", (_e, cx) => { this.typing = true; cx.notify(); });
    this.input.on("blur", (_e, cx) => { this.typing = false; cx.notify(); });
    this.refresh(cx);
    cx.timer.every(500, cx => this.refreshIfDue(cx));
  }

  refreshIfDue(cx) {
    const active = window()?.active !== false, context = this.context;
    const refocused = active && this.windowActive === false;
    this.windowActive = active;
    if (!context) return;
    if (refocused && (context.dirtyAt || !context.watch)) context.catchUp = true;
    if (!active || this.loading) return;
    const now = Date.now();
    if (context.catchUp || (context.dirtyAt && now >= context.watchAt) || now >= context.pollAt) this.refresh(cx);
  }

  watch(root, context, cx) {
    if (context.on || context.watch?.root === root) return;
    context.watch?.pending?.cancel();
    const watch = { root };
    context.watch = watch;
    cx.spawn(async cx => {
      try {
        while (this.context === context && context.watch === watch) {
          watch.pending = watchFolder(root);
          const paths = await watch.pending;
          if (paths.length && context.watch === watch && this.current(context)) {
            context.dirtyAt = Date.now() + 1;
            this.refreshIfDue(cx);
          }
        }
      } catch {
        if (context.watch === watch) context.watch = null;
      }
    });
  }

  current(context) {
    return this.context === context && key() === context.key;
  }

  // Shows the tree of the repo around the folder, opened down to that folder the first time.
  enter(root, prefix, on, cx) {
    const id = JSON.stringify([on, root]);
    const tree = this.trees.get(id) ?? { root, on, entries: new Map(), folders: new Set(), pending: new Set(), visited: new Set(), marks: {}, file: null, line: null };
    this.trees.delete(id); this.trees.set(id, tree);
    if (this.trees.size > MAX_TREES) this.trees.delete(this.trees.keys().next().value);
    if (prefix && !tree.visited.has(prefix)) {
      tree.visited.add(prefix);
      for (const folder of [...parents(prefix), prefix]) tree.folders.add(folder);
      this.reveal = prefix;
    }
    if (this.tree !== tree) {
      this.tree = tree; this.clear();
      if (tree.file) this.load(cx);
    }
    return tree;
  }

  async loadFolder(path, tree) {
    const entries = await directory(under(tree.root, path), tree.on);
    if (path && !tree.folders.has(path)) return;
    const used = [...tree.entries.entries()].filter(([p]) => p !== path).reduce((n, [, e]) => n + e.length, 0);
    tree.entries.set(path, entries.slice(0, Math.max(0, Math.min(PER_FOLDER, TOTAL - used))).sort((a, b) => Number(b.dir) - Number(a.dir) || a.name.localeCompare(b.name)));
    if (entries.length > PER_FOLDER || used + entries.length > TOTAL) tree.limited = true;
  }

  refresh(cx) {
    const { cwd, on } = location(), next = key();
    const visiting = next !== this.context?.key;
    if (visiting) {
      this.context?.watch?.pending?.cancel();
      this.context = { key: next, on, dirtyAt: 0 };
      this.loading = false; this.error = null;
      if (!cwd) { this.tree = null; this.clear(); }
    }
    const context = this.context, now = Date.now();
    if (!cwd) {
      context.catchUp = false;
      context.dirtyAt = 0;
      context.pollAt = now + 10000;
      return;
    }
    if (this.loading) return;
    if (context.catchUp && !context.dirtyAt) context.dirtyAt = now + 1;
    const request = {
      after: visiting ? now + 1 : context.dirtyAt || (context.lastStatus ?? -1) + 1,
      visiting,
      urgent: visiting || context.catchUp,
      allowInactive: visiting,
    };
    context.catchUp = false;
    context.pollAt = context.watchAt = now + 10000;
    this.loading = true;
    cx.spawn(async cx => {
      try {
        // --show-prefix, not cwd minus root: git resolves symlinks in the root.
        const top = await exec("git", ["rev-parse", "--show-toplevel", "--show-prefix"], { cwd, on }).catch(() => null);
        if (!this.current(context)) return;
        const repo = top?.code === 0;
        const [root, prefix = ""] = repo ? top.stdout.split("\n") : [cwd];
        const tree = this.enter(root, prefix.replace(/\/$/, ""), on, cx);
        context.ready = true;
        this.watch(root, context, cx);
        const dirtyAtListing = context.dirtyAt;
        tree.limited = false;
        for (const path of ["", ...tree.folders]) {
          try { await this.loadFolder(path, tree); }
          catch (e) {
            if (!path) throw e;
            tree.folders.delete(path); tree.entries.delete(path); // The folder is gone.
          }
          if (!this.current(context)) return;
        }
        cx.notify();
        if (tree.file && !request.visiting) this.load(cx);
        tree.names = null;
        if (this.filter) this.listNames(tree, cx);
        const marks = {};
        let covered = dirtyAtListing;
        if (repo) {
          const scan = await repoStatus(root, on, request, cx, () => this.context === context);
          if (!scan || !this.current(context)) return;
          const { status, started, pollAt, watchAt } = scan;
          context.lastStatus = started;
          context.pollAt = pollAt;
          context.watchAt = watchAt;
          covered = Math.min(dirtyAtListing, started);
          if (request.urgent && request.after > started) context.catchUp = true;
          if (status?.code === 0) for (const entry of status.stdout.split("\0").filter(Boolean).slice(0, TOTAL)) {
            const xy = entry.slice(0, 2), path = entry.slice(3);
            const conflict = xy.includes("U") || xy === "AA" || xy === "DD";
            marks[path] = conflict ? "U" : xy.includes("D") ? "D" : xy === "??" || xy.includes("A") ? "A" : "M";
            for (const folder of parents(path)) marks[folder] ??= "•";
          }
        } else {
          context.watchAt = Date.now();
        }
        if (context.dirtyAt <= covered) context.dirtyAt = 0;
        tree.marks = marks; this.error = null;
      } catch (e) { if (this.current(context)) this.error = String(e); }
      finally {
        if (this.context === context) this.loading = false;
        cx.notify();
      }
    });
  }

  // Every file git doesn't ignore. Outside a repo only the open folders are searched: the root can be all of $HOME.
  listNames(tree, cx) {
    const names = tree.names = [...tree.entries].flatMap(([folder, entries]) => entries.filter(e => !e.dir).map(e => folder ? `${folder}/${e.name}` : e.name));
    cx.spawn(async cx => {
      const r = await exec("git", ["ls-files", "--cached", "--others", "--exclude-standard", "--deduplicate", "-z"], { cwd: tree.root, on: tree.on }).catch(() => null);
      if (r?.code !== 0 || tree.names !== names) return;
      tree.names = r.stdout.split("\0").filter(Boolean);
      cx.notify();
    });
  }

  // Paths with every word of the filter, those with all of them in the file name first.
  matches() {
    const words = this.filter.split(/\s+/), named = [], rest = [];
    for (const path of this.tree?.names ?? []) {
      const lower = path.toLowerCase();
      if (!words.every(word => lower.includes(word))) continue;
      const name = lower.slice(lower.lastIndexOf("/") + 1);
      (words.every(word => name.includes(word)) ? named : rest).push(path);
      if (named.length >= MAX_MATCHES) break;
    }
    return [...named, ...rest].slice(0, MAX_MATCHES).map(path => {
      const at = path.lastIndexOf("/");
      return { path, name: path.slice(at + 1), folder: path.slice(0, Math.max(0, at)), dir: false, depth: 0 };
    });
  }

  edit() {
    const { root, file, line } = this.tree;
    run("tab.new", { folder: root, argv: ["nvim", ...(line ? [`+${line}`] : []), file] });
  }

  // Selects it in its parent folder: a plain `open` would launch a folder that is an app bundle.
  showInFinder(file, cx) {
    if (this.tree.on) { notify({ title: "Can't show in Finder", body: `This file is on ${this.tree.on}`, level: "warning" }); return; }
    cx.spawn(async () => {
      const error = await exec("open", ["-R", file]).then(r => r.code === 0 ? null : r.stderr.trim(), String);
      if (error !== null) notify({ title: "Can't show in Finder", body: error, level: "error" });
    });
  }

  toggle(path, cx) {
    const tree = this.tree;
    if (tree.folders.has(path)) {
      for (const folder of [...tree.folders]) if (folder === path || folder.startsWith(path + "/")) {
        tree.folders.delete(folder);
        tree.entries.delete(folder);
      }
    } else this.expand([path], tree, cx);
    cx.notify();
  }

  expand(paths, tree, cx) {
    for (const path of paths) {
      tree.folders.add(path);
      if (tree.entries.has(path) || tree.pending.has(path)) continue;
      tree.pending.add(path);
      cx.spawn(async cx => {
        try { await this.loadFolder(path, tree); }
        catch (e) { tree.folders.delete(path); if (this.tree === tree) this.error = String(e); }
        finally { tree.pending.delete(path); cx.notify(); }
      });
    }
  }

  clear() {
    this.rows = []; this.longest = 0; this.message = null; this.source = null; this.shown = null; this.reading = null;
  }

  // Takes an absolute path: a file outside the tree shows too, just without a row.
  open(file, line, cx) {
    const tree = this.tree, path = inside(tree.root, file);
    tree.file = file; tree.line = line ?? null;
    if (path) { this.expand(parents(path), tree, cx); this.reveal = path; }
    this.clear();
    this.load(cx);
    cx.notify();
  }

  load(cx) {
    const tree = this.tree, { file, on, root } = tree, dark = settings().dark;
    const reading = this.reading = {};
    const current = () => this.reading === reading && this.tree === tree && tree.file === file;
    cx.spawn(async cx => {
      let text = null, message = null;
      try {
        text = await readTextFile(file, { on });
        if (text === null) message = "This file is no longer available";
        else if (text.includes("\0")) message = "Binary file · no text preview";
      } catch { message = "Cannot preview this file (binary, too large, or unreadable)"; }
      if (!current()) return;
      if (message) { this.clear(); this.message = message; cx.notify(); return; }
      const source = JSON.stringify([dark, text]);
      if (this.source === source) return;
      const rows = fileRows(text.slice(0, MAX_CHARS));
      if (text.length > MAX_CHARS) rows.push({ text: "… (file truncated)" });
      // A new file shows at once in plain text; a refresh keeps the old colors until the new ones are ready.
      if (this.shown !== file) {
        this.setRows(rows); this.shown = file;
        this.scroll.scroll_to_item(tree.line ? Math.min(tree.line, rows.length) - 1 : 0, tree.line ? "center" : "top");
        cx.notify();
      }
      const painted = await this.paint(rows, file, dark, root, on);
      if (!current()) return;
      this.setRows(painted); this.source = source; this.dark = dark;
      cx.notify();
    });
  }

  // Adds colored spans to the rows; any row bat can't match exactly stays plain.
  async paint(rows, file, dark, root, on) {
    const result = await exec("sh", ["-c", PAINT, "paint", dark ? "Catppuccin Mocha" : "Catppuccin Latte", file], { on, timeout: 10000 }).catch(() => null);
    if (result?.code !== 0) return rows;
    const lines = parseAnsi(result.stdout.replace(/\r/g, ""));
    return rows.map((row, i) => {
      const line = lines[i];
      return line && line.spans.length <= MAX_SPANS && (untab(line.text) || " ") === row.text ? { ...row, spans: untabSpans(line.spans) } : row;
    });
  }

  setRows(rows) {
    this.rows = rows; this.message = null;
    this.longest = rows.reduce((longest, row) => Math.max(longest, displayColumns(row.text)), 0);
  }

  viewDiff() {
    setShared("changes.open", { on: this.tree.on, file: this.tree.file });
    run("layout.select", { stack: "panel-body", child: "changes" });
  }

  visible(prefix = "", depth = 0, out = []) {
    if (depth > 40) return out;
    for (const entry of this.tree?.entries.get(prefix) ?? []) {
      if (out.length >= TOTAL) break;
      const path = prefix ? `${prefix}/${entry.name}` : entry.name;
      out.push({ ...entry, path, depth });
      if (entry.dir && this.tree.folders.has(path)) this.visible(path, depth + 1, out);
    }
    return out;
  }

  markColor(mark, t) {
    return mark === "A" ? t.ansi2 : mark === "D" || mark === "U" ? t.ansi1 : t.blocked;
  }

  treeRow({ name, dir, path, depth, folder }, t) {
    const tree = this.tree, file = under(tree.root, path), mark = tree.marks[path];
    return h_flex().id(`file-${path}`).h(TREE_ROW).flex_none().pl(8 + depth * 14).pr(8).gap(7).items_center().rounded(7).cursor_pointer()
      .when(tree.file === file, e => e.bg(t.selected)).hover(s => s.bg(t.hover))
      .drag_paths([file], { on: tree.on })
      .on_click((e, cx) => e.modifiers.platform && window()?.platform === "macos" ? this.showInFinder(file, cx)
        : dir ? this.toggle(path, cx) : this.open(file, null, cx))
      .child(dir ? svg(`mods/files/chevron-${tree.folders.has(path) ? "down" : "right"}.svg`).size(12).flex_none().text_color(t.dim) : div().w(12).flex_none())
      .child(svg(`mods/files/${dir ? "folder" : "file"}.svg`).size(14).flex_none().text_color(t.muted))
      .child(folder === undefined
        ? div().flex_1().min_w(0).truncate().child(name)
        : h_flex().flex_1().min_w(0).gap(6).child(div().flex_none().max_w_full().truncate().child(name)).child(div().flex_1().min_w(0).text_size(11).text_color(t.dim).truncate().child(folder)))
      .when(Boolean(mark), e => e.child(div().flex_none().text_size(11).text_color(this.markColor(mark, t)).child(mark)));
  }

  fileTree(rows, t) {
    return v_flex().id("files-tree").absolute().inset_0().overflow_y_scroll().track_scroll(this.treeScroll).p(6)
      .children(rows.map(row => this.treeRow(row, t)))
      .when(Boolean(this.error) || !rows.length, e => e.child(div().p(8).text_color(t.dim).child(this.error || (this.loading ? "Loading files…" : this.filter ? "No matches" : this.tree ? "No files" : "No folder"))))
      .when(Boolean(this.tree?.limited), e => e.child(div().p(8).text_size(11).text_color(t.dim).child(`Showing up to ${PER_FOLDER} entries per folder and ${TOTAL} in total`)));
  }

  previewBar(t) {
    const { root, file, marks } = this.tree, path = inside(root, file), mark = path && marks[path];
    return h_flex().h(30).flex_none().pl(12).pr(6).gap(8).items_center().border_b(1).border_color(t.border).text_size(12)
      .child(div().flex_1().min_w(0).truncate().text_color(t.muted).child(path ?? file))
      .when(Boolean(mark), e => e
        .child(div().flex_none().text_size(11).text_color(this.markColor(mark, t)).child(mark))
        .child(this.action("diff", "View diff", t, () => this.viewDiff())))
      .child(this.action("edit", "Edit", t, () => this.edit()));
  }

  action(id, label, t, run) {
    return div().id(`files-${id}`).flex_none().h(20).px(7).flex().items_center().rounded(4).text_size(11).text_color(t.muted).cursor_pointer()
      .hover(s => s.bg(t.hover).text_color(t.foreground)).on_click(run).child(label);
  }

  codeRow({ text, spans }, number, t, size) {
    return h_flex().w_full().h(rowHeight(size)).flex_none().gap(10).when(number === this.tree.line, e => e.bg(t.selected))
      .child(div().w(this.gutter(size)).flex_none().text_right().text_color(t.dim).child(String(number)))
      .child(spans
        ? h_flex().flex_1().min_w(0).overflow_hidden().children(spans.map(span => div().flex_none().whitespace_nowrap().when(Boolean(span.color), e => e.text_color(span.color)).child(span.text)))
        : div().flex_1().min_w(0).truncate().child(text));
  }

  gutter(size) { return Math.ceil(Math.max(4, String(this.rows.length).length) * charWidth(size)) + 2; }

  preview(t, size) {
    if (!this.tree?.file) return div().flex_1().min_h(0).p(12).text_size(11).text_color(t.dim).child("Select a file to view it");
    return v_flex().flex_1().min_h(0).min_w(0).child(this.previewBar(t))
      .child(this.message || !this.rows.length
        ? div().flex_1().p(12).text_color(t.dim).child(this.message ?? "Loading file…")
        : div().flex_1().min_h(0).relative().font_family(settings().font_family ?? "JetBrains Mono").text_size(size)
          .child(div().id("files-code-x").size_full().overflow_x_scrollbar()
            .child(div().w_full().min_w(Math.max(300, this.longest * charWidth(size) + this.gutter(size) + 20)).h_full()
              .child(v_virtual_list("files-code", this.rows.length, rowHeight(size), i => String(i),
                range => this.rows.slice(range.start, range.end).map((row, i) => this.codeRow(row, range.start + i + 1, t, size))).track_scroll(this.scroll).size_full())))
          .child(Scrollbar.vertical("files-code").viewport_from_layout().absolute().inset_0()));
  }

  render(cx) {
    if (key() !== this.context?.key) this.refresh(cx);
    else this.refreshIfDue(cx);
    if (!checking()) {
      const request = shared("files.open");
      if (request) { this.wanted = request; setShared("files.open", null); }
    }
    // Only once the focused pane's own tree is up: a request can arrive along with a change of pane.
    if (this.wanted && this.context?.ready) {
      const { on, file, line } = this.wanted;
      this.wanted = null;
      if (on === this.tree?.on) this.open(file, line, cx);
    }
    if (this.tree?.file && this.dark !== undefined && this.dark !== settings().dark) { this.dark = settings().dark; this.load(cx); }

    const t = theme(), size = settings().font_size, rows = this.filter ? this.matches() : this.visible();
    const name = this.tree?.root.split("/").pop() ?? "";
    if (!checking() && shared("files.root") !== name) setShared("files.root", name);
    if (this.reveal && !this.filter) {
      const at = rows.findIndex(row => row.path === this.reveal);
      if (at >= 0) { this.treeScroll.scroll_to_item(at); this.reveal = null; }
    }
    const split = !this.width || this.width >= SPLIT_MIN;
    const tree = () => v_flex().size_full().min_h(0)
      .child(div().id("files-filter").flex_none().h(28).mt(6).mx(6).px(8).flex().items_center().rounded(7).border_1().border_color(this.typing ? t.accent : t.border).cursor_text()
        .on_key_down((e, cx) => {
          if (e.key !== "escape") return;
          cx.stop_propagation();
          this.input.set_value(""); this.filter = ""; this.input.blur(); cx.notify();
        })
        .child(Input.new(this.input).h_full().text_size(12).text_color(t.foreground)))
      .child(div().flex_1().min_h(0).relative().child(this.fileTree(rows, t)).child(Scrollbar.vertical("files-tree").absolute().inset_0()));
    return v_flex().id("files").on_size_change(({ width }, cx) => {
      const before = this.width; this.width = width / settings().zoom;
      if (!before || (before >= SPLIT_MIN) !== (this.width >= SPLIT_MIN)) cx.notify();
    }).size_full().min_h(0).overflow_hidden().text_color(t.foreground).text_size(13)
      .child(split
        ? div().flex_1().min_h(0).relative().child(div().absolute().inset_0().child(h_resizable("files-split").size_full()
          .on_resize(([list]) => { this.listWidth = Math.round(list); localStorage.setItem("list.width", String(this.listWidth)); })
          .child(resizable_panel().size(this.listWidth).size_range(140, 600).child(div().size_full().relative().border_r(1).border_color(t.border).child(tree())))
          .child(resizable_panel().size_range(240).child(v_flex().size_full().min_w(0).child(this.preview(t, size))))))
        : v_flex().flex_1().min_h(0)
          .child(div().flex_1().min_h(80).child(tree()))
          .when(Boolean(this.tree?.file), e => e.child(v_flex().flex_1().min_h(0).border_t(1).border_color(t.border).child(this.preview(t, size)))));
  }
}
