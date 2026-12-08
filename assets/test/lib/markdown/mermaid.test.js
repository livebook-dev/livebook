import { buildSync } from "esbuild";
import { JSDOM } from "jsdom";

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

const { window } = new JSDOM("<!doctype html>", {
  url: "http://localhost",
  runScripts: "outside-only",
});
let Markdown, render;

beforeAll(() => {
  // Use the browser build so Jest can load the same ESM dependencies as Livebook.
  const bundle = buildSync({
    stdin: {
      contents:
        'export { default as Markdown } from "./js/lib/markdown"; export { render } from "pele";',
      resolveDir: process.cwd(),
    },
    bundle: true,
    format: "iife",
    globalName: "renderer",
    write: false,
  });
  window.HTMLCanvasElement.prototype.getContext = () => null;
  ({ Markdown, render } = window.eval(
    bundle.outputFiles[0].text + "\nrenderer",
  ));
});

afterAll(() => window.close());

async function renderMarkdownDiagram(source) {
  const container = window.document.createElement("div");
  const ready = new Promise((resolve) => {
    const observer = new window.MutationObserver(() => {
      observer.disconnect();
      resolve(container.querySelector(".mermaid"));
    });
    observer.observe(container, { childList: true });
  });
  new Markdown(container, "```mermaid\n" + source + "\n```");
  return ready;
}

test.each(diagrams)("preserves the SVG for %s", async (source) => {
  const { svg } = render(source, { images: false, links: false });
  const expected = new window.DOMParser().parseFromString(svg, "text/html").body
    .firstElementChild;
  const diagram = await renderMarkdownDiagram(source);
  expect(diagram.firstElementChild.isEqualNode(expected)).toBe(true);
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
