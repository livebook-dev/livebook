// @vitest-environment jsdom
import { beforeAll, expect, test, vi } from "vitest";
import { render } from "pele";
import Markdown from "../../../js/lib/markdown";

const diagrams = [
  "flowchart LR\nA-->B",
  "sequenceDiagram\nAlice->>Bob: Hello",
  "classDiagram\nAnimal <|-- Duck",
  "stateDiagram-v2\n[*] --> Ready",
  "erDiagram\nAUTHOR ||--o{ BOOK : writes",
  'pie\n"Books": 4',
  "gantt\ndateFormat YYYY-MM-DD\nRead :a, 2025-01-01, 2d",
  "gitGraph\ncommit",
  "mindmap\n  root\n    Branch",
  "timeline\n2025 : Launch",
  "journey\nsection Reading\nOpen book: 5: Reader",
  'xychart-beta\nx-axis ["A", "B"]\nbar [1, 2]',
  "quadrantChart\nBook: [0.2, 0.3]",
  "requirementDiagram\nrequirement reading {\nid: 1\ntext: Read\nrisk: low\nverifymethod: test\n}",
  'C4Context\nPerson(reader, "Reader")',
  "sankey-beta\nBooks,Readers,5",
  'block-beta\na["Book"]',
  'packet-beta\n0-7: "Header"',
  "kanban\n  todo[To do]\n    task[Read]",
  "architecture-beta\nservice api(server)[API]",
  'radar-beta\naxis a["A"], b["B"], c["C"]\ncurve x["X"]{1, 2, 3}',
  'treemap-beta\n"Library"\n    "Books": 5',
  "info",
  "agentflow-beta\nA-->B",
  "usecase-beta\nactor Reader",
  'railroad-ebnf-beta\nstart = "read" ;',
  "treeView-beta\nroot/\n  child",
  "venn-beta\nset A",
  'cynefin-beta\n  clear\n    "Read"',
  "wardley-beta\ncomponent Book [0.5, 0.5]",
  "swimlane-beta LR\nsubgraph Reader\nOpen[Open book]\nend",
  "ishikawa-beta\neffect Slow",
  "eventmodeling\ntf 01 cmd Read",
];

beforeAll(() => {
  // jsdom has no canvas. Pele falls back to its built-in font metrics.
  vi.spyOn(HTMLCanvasElement.prototype, "getContext").mockReturnValue(null);
});

async function renderMarkdownDiagram(source) {
  const container = document.createElement("div");
  new Markdown(container, "```mermaid\n" + source + "\n```");
  return vi.waitFor(() => {
    const diagram = container.querySelector(".mermaid");
    expect(diagram).toBeTruthy();
    return diagram;
  });
}

test.each(diagrams)("preserves the SVG for %s", async (source) => {
  const { svg } = render(source, { images: false, links: false });
  const expected = new DOMParser().parseFromString(svg, "text/html").body
    .firstElementChild;
  const diagram = await renderMarkdownDiagram(source);
  expect(diagram.firstElementChild).toEqual(expected);
});

test("displays HTML in a diagram error as text", async () => {
  const diagram = await renderMarkdownDiagram(
    "flowchart LR\nA --> <b>text</b>",
  );
  expect(diagram.querySelector(".error-box").textContent).toContain(
    "<b>text</b>",
  );
  expect(diagram.querySelector("b")).toBeNull();
});
