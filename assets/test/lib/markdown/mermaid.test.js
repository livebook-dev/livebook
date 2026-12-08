import mermaid from "mermaid";
import { renderMermaid } from "../../../js/lib/markdown/mermaid";

jest.mock("mermaid", () => ({ initialize: jest.fn(), render: jest.fn() }));

test("escapes HTML in Mermaid errors", async () => {
  mermaid.render.mockRejectedValueOnce(new Error("<b>'1'</b>"));
  const html = await renderMermaid("invalid diagram", {});
  expect(html).toContain("&lt;b&gt;&#39;1&#39;&lt;/b&gt;");
});
