import { expect, test, vi } from "vitest";
import mermaid from "mermaid";
import { renderMermaid } from "../../../js/lib/markdown/mermaid";

test("escapes HTML in Mermaid errors", async () => {
  vi.spyOn(mermaid, "render").mockRejectedValueOnce(new Error("<b>'1'</b>"));
  const html = await renderMermaid("invalid diagram", {});
  expect(html).toContain("&lt;b&gt;&#39;1&#39;&lt;/b&gt;");
});
