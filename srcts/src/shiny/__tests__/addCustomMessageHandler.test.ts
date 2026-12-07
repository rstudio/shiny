import assert from "node:assert/strict";
import test from "node:test";

// `shinyapp.ts` pulls in modules (e.g. errorConsole.ts) that register a
// `window` event listener as an import-time side effect, so a minimal stub
// is needed to import it under Node's test runner (no DOM). The dynamic
// import is deferred into each test because top-level await isn't supported
// here; Node caches the module, so this only loads it once.
async function loadShinyapp() {
  (globalThis as { window?: unknown }).window ??= {
    addEventListener: () => {
      /* no-op */
    },
  };

  return import("../shinyapp");
}

void test("addCustomMessageHandler() accepts a handler that takes no arguments", async () => {
  const { addCustomMessageHandler } = await loadShinyapp();
  let called = false;

  assert.doesNotThrow(() => {
    addCustomMessageHandler("test-zero-arg-handler", () => {
      called = true;
    });
  });

  assert.equal(called, false);
});

void test("addCustomMessageHandler() still rejects a non-function handler", async () => {
  const { addCustomMessageHandler } = await loadShinyapp();

  assert.throws(
    () =>
      addCustomMessageHandler(
        "test-non-function-handler",
        "not a function" as never,
      ),
    /handler must be a function/,
  );
});
