import { beforeEach, expect, test, vi } from "vitest";
import JSView from "../../js/hooks/js_view";

// The channel module reads the CSRF token from the page on load
vi.mock("../../js/hooks/js_view/channel", () => ({}));

let view;

beforeEach(() => {
  view = Object.assign(Object.create(JSView), {
    childReadyPromise: Promise.resolve(),
    initReceived: false,
    initFailed: false,
    initSeq: null,
    earlyEvents: [],
    postMessage: vi.fn(),
  });
});

async function postedMessages() {
  await view.childReadyPromise;
  return view.postMessage.mock.calls.map(([message]) => message);
}

test("delivers events that arrive before the initial data they follow", async () => {
  view.handleServerEvent("number", 1, 11);
  view.handleServerEvent("number", 2, 12);
  view.handleServerInit({ n: 0 }, 10);
  view.handleServerEvent("number", 3, 13);

  expect(await postedMessages()).toEqual([
    { type: "init", data: { n: 0 } },
    { type: "event", event: "number", payload: 1 },
    { type: "event", event: "number", payload: 2 },
    { type: "event", event: "number", payload: 3 },
  ]);
});

test("ignores events that the initial data already accounts for", async () => {
  view.handleServerEvent("number", 1, 8);
  view.handleServerInit({ n: 2 }, 10);
  view.handleServerEvent("number", 2, 9);

  expect(await postedMessages()).toEqual([{ type: "init", data: { n: 2 } }]);
});

test("ignores early events without a sequence number", async () => {
  view.handleServerEvent("number", 1, null);
  view.handleServerInit({ n: 1 }, null);
  view.handleServerEvent("number", 2, null);

  expect(await postedMessages()).toEqual([
    { type: "init", data: { n: 1 } },
    { type: "event", event: "number", payload: 2 },
  ]);
});
