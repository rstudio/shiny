import assert from "node:assert/strict";
import test from "node:test";

import { OutputProgressReporter } from "../outputProgress";

// Drive an output through one full render cycle, ending at VALUE.
function renderOnce(reporter: OutputProgressReporter, name: string): void {
  reporter.updateStateFromMessage({
    recalculating: { name, status: "recalculating" },
  });
  reporter.updateStateFromMessage({
    recalculating: { name, status: "recalculated" },
  });
  reporter.updateStateFromMessage({
    values: { [name]: "a value" },
    errors: {},
    inputMessages: [],
  });
}

void test("a second render cycle without an invalidation is an illegal transition", () => {
  const reporter = new OutputProgressReporter();

  renderOnce(reporter, "out");

  // The output is now in the VALUE state, so `recalculating` has no legal edge.
  assert.throws(
    () => renderOnce(reporter, "out"),
    /output 'out' is recalculating[\s\S]*unexpected state of: 'value'/,
  );
});

void test("reset() lets an output start a fresh render cycle", () => {
  const reporter = new OutputProgressReporter();

  renderOnce(reporter, "out");
  reporter.reset();

  // Back at INITIAL, so the cycle a reconnected session sends is legal again.
  assert.doesNotThrow(() => renderOnce(reporter, "out"));
});

void test("reset() clears pending progress changes", () => {
  const reporter = new OutputProgressReporter();

  reporter.updateStateFromMessage({
    recalculating: { name: "out", status: "recalculating" },
  });
  reporter.reset();

  assert.equal(reporter.takeChanges().size, 0);
  assert.equal(reporter.isRecalculating("out"), false);
});

const emptyFlush = { values: {}, errors: {}, inputMessages: [] };

void test("an output the server hasn't mentioned is not recalculating", () => {
  const reporter = new OutputProgressReporter();

  assert.equal(reporter.isRecalculating("out"), false);
});

void test("markInitial() makes the given outputs recalculating", () => {
  const reporter = new OutputProgressReporter();

  reporter.markInitial(["a", "b"]);

  assert.equal(reporter.isRecalculating("a"), true);
  assert.equal(reporter.isRecalculating("b"), true);
  assert.deepEqual(
    [...reporter.takeChanges()],
    [
      ["a", true],
      ["b", true],
    ],
  );
});

void test("the first flush stops an initial output the server never mentioned from recalculating", () => {
  const reporter = new OutputProgressReporter();
  reporter.markInitial(["rendered", "never"]);
  reporter.takeChanges();

  renderOnce(reporter, "rendered");

  assert.equal(reporter.isRecalculating("never"), false);
  assert.deepEqual(
    [...reporter.takeChanges()],
    [
      ["rendered", false],
      ["never", false],
    ],
  );
});

void test("an output the server starts later goes through a full render cycle", () => {
  // e.g. `output$x <- renderPlot()` inside `observeEvent()`, or an output in
  // freshly rendered dynamic UI
  for (const initial of [true, false]) {
    const reporter = new OutputProgressReporter();
    if (initial) {
      reporter.markInitial(["out"]);
      reporter.updateStateFromMessage(emptyFlush);
    }
    reporter.takeChanges();

    reporter.updateStateFromMessage({
      recalculating: { name: "out", status: "recalculating" },
    });
    assert.equal(reporter.isRecalculating("out"), true);
    assert.deepEqual([...reporter.takeChanges()], [["out", true]]);

    reporter.updateStateFromMessage({
      recalculating: { name: "out", status: "recalculated" },
    });
    reporter.updateStateFromMessage({ ...emptyFlush, values: { out: "a" } });
    assert.equal(reporter.isRecalculating("out"), false);
  }
});

void test("an unmentioned output can be invalidated before it starts", () => {
  const reporter = new OutputProgressReporter();

  reporter.updateStateFromMessage({
    progress: { type: "binding", message: { id: "out", persistent: false } },
  });

  assert.equal(reporter.isRecalculating("out"), true);
});

void test("markInitial() after reset() makes rendered outputs recalculating again", () => {
  // On reconnect, the new session renders every output again.
  const reporter = new OutputProgressReporter();
  renderOnce(reporter, "out");
  reporter.takeChanges();

  reporter.reset();
  reporter.markInitial(["out"]);

  assert.equal(reporter.isRecalculating("out"), true);
  assert.deepEqual([...reporter.takeChanges()], [["out", true]]);
});
