import { readTextFile, run, setShared } from "herdr";

// Folders, images and anything else that isn't text go on to the system's opener.
export async function handleLink({ link, source }) {
  if (link.kind !== "file" || !link.path || source.machine) return "pass";
  const text = await readTextFile(link.path).catch(() => null);
  if (text === null || text.includes("\0")) return "pass";
  // The panel follows the focused pane, so the clicked one has to be it.
  if (source.pane) run("pane.focus", { pane: source.pane });
  setShared("files.open", { on: null, file: link.path, line: link.line });
  run("layout.select", { stack: "panel-body", child: "files" });
  run("layout.show", { id: "panel" });
  return "handled";
}
