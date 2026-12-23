import { View, div } from "gpui-kit";
import { agents, checking, setBadge } from "herdr";

// Draws nothing: it lives in an empty strip of the layout only to keep the Dock badge current.
export default class Badge extends View {
  init() {
    this.text = undefined;
  }

  render() {
    const blocked = agents().filter((a) => a.status === "blocked").length;
    const text = blocked ? String(blocked) : null;
    if (text !== this.text && !checking()) {
      this.text = text;
      setBadge(text);
    }
    return div().size_full();
  }

  async close() {
    setBadge(null);
  }
}
