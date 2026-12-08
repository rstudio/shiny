/*
 * A state machine for tracking Shiny output progress.
 *
 * Although there are a handful of possible states, the ultimate goal here is to
 * be able to say whether a given output `isRecalculating()` or not (and thus,
 * whether we should show progress indication or not).
 *
 * The diagram below depicts the state machine. Each node represents a possible
 * state and each edge represents a server-->client message that moves outputs
 * from one state to another. If a node name is all caps, then the output should
 * be showing a busy state when visible (i.e., `binding.showProgress(true)`).
 *
 * A more polished SVG version of this diagram can be found here:
 * https://github.com/rstudio/shiny/blob/main/inst/diagrams/outputProgressStateMachine.svg
 *
 * +---------+ recalculating  +---------+
 * | INITIAL +--------------->| RUNNING |<----------------+
 * +---------+                +---+-----+                 |
 *               +-----------/     |                      |
 *               |              recalculated              |
 *               |                 |                      |
 *               |              +--v---+---------------+  |
 *               |           +--+ IDLE +--+-------+    |  |
 *               |           |  +------+  |       |    |  |
 *             1 |          2|           3|      4|    |  |
 *               v           v            v       v    |  |
 *          +------------+ +------+  +-----+   +-----+ |  |
 *          | PERSISTENT | |cancel|  |value|   |error| |  |
 *          +-------+----+ +---+--+  +-+---+   +-+---+ |  |
 *                  |         5|      5|         |     |  |
 *                 5|          v       v        5|     |  |
 *                  |       +-------------+      |     |  |
 *                  +------>| INVALIDATED |<-----+     |  |
 *                          +-----+-------+<-----------+  |
 *                                |                       |
 *                                |    recalculating      |
 *                                +-----------------------+
 *
 *  1. {progress: {type: "binding", message: {persistent: true}}}
 *  2. No message
 *  3. Value
 *  4. Error
 *  5. {progress: {type: "binding"}}
 *
 * Not pictured above (but in the SVG): an UNSCHEDULED state, which is not
 * recalculating. Outputs the server hasn't mentioned yet are UNSCHEDULED,
 * except those the browser told the server about in its `init` message, which
 * markInitial() puts at INITIAL.
 * The server reads that `init` before running any app code, so every INITIAL
 * output it intends to compute now is mentioned before its first round ends
 * with a flush message. Edges:
 *
 *  - INITIAL -> UNSCHEDULED on a flush message: the server isn't computing it
 *    (it's hidden, assigned later such as in `observeEvent()`, or drawn some
 *    other way than `output[[id]] <- render*()`).
 *  - UNSCHEDULED -> RUNNING on `recalculating`, and -> INVALIDATED on 5. This
 *    is also where an output added after `init` (e.g. by `renderUI()`) starts,
 *    since the server has to learn about it before it can compute it.
 */

// The possible states of a given output.
enum OutputStates {
  Initial = "initial",
  Running = "running",
  Idle = "idle",
  Value = "value",
  Error = "error",
  Cancel = "cancel",
  Persistent = "persistent",
  Invalidated = "invalidated",
  Unscheduled = "unscheduled",
}

// Server->client messages that have an impact on output progress state.
// These derive from the Session's defineOutput() method.
type RecalculatingMessage = {
  recalculating: {
    name: string;
    status: "recalculated" | "recalculating";
  };
};

type FlushMessage = {
  errors: { [key: string]: unknown };
  values: { [key: string]: unknown };
  inputMessages: [];
};

type ProgressMessage = {
  progress: {
    type: "binding";
    message: {
      id: string;
      persistent: boolean;
    };
  };
};

// A generic server->client message type.
type Message = { [key: string]: unknown };

// The state machine that tracks the progress of outputs in a Shiny app.
class OutputProgressReporter {
  private outputStates: Map<string, OutputStates> = new Map();
  // A map of outputs that have changed their progress status since the last call to takeChanges().
  // The value is true if the output is recalculating, and false otherwise.
  private changedOutputs: Map<string, boolean> = new Map();

  takeChanges(): Map<string, boolean> {
    const result = this.changedOutputs;
    this.changedOutputs = new Map();
    return result;
  }

  // Forget everything we know about output state.
  //
  // Call this when the client is about to start a new session on the server
  // (i.e., on reconnect). The new session restarts every output's lifecycle at
  // INITIAL, so state left over from the previous session would make the next
  // `recalculating` message look like an illegal transition.
  reset(): void {
    this.outputStates = new Map();
    this.changedOutputs = new Map();
  }

  // Mark outputs whose existence was just reported to a new server session (in
  // its `init` message), so they show progress until the server's first round
  // ends.
  markInitial(names: Iterable<string>): void {
    for (const name of names) {
      this.#setState(name, OutputStates.Initial);
    }
  }

  // Returns whether the output is recalculating or not.
  isRecalculating(name: string): boolean {
    const state = this.#getState(name);

    // The blue nodes in the state machine diagram
    const recalculatingStates = [
      OutputStates.Initial,
      OutputStates.Running,
      OutputStates.Idle,
      OutputStates.Persistent,
      OutputStates.Invalidated,
    ];

    return recalculatingStates.includes(state);
  }

  // Update output state based on the message received from the server.
  // Note that any message can be passed to this method, but only the
  // messages that are relevant to output progress do anything to the state.
  updateStateFromMessage(message: Message): void {
    if (isRecalculatingMessage(message)) {
      // The "1st level" of the state machine diagram
      this.#updateStateFromRecalculating(message);
    }

    if (isFlushMessage(message)) {
      // The "2nd level" of the state machine diagram
      this.#updateStateFromFlush(message);
    }

    if (isProgressMessage(message)) {
      // The "3rd level" of the state machine diagram
      this.#updateStateFromProgress(message);
    }
  }

  #updateStateFromRecalculating(message: RecalculatingMessage): void {
    const { name, status } = message.recalculating;

    const state = this.#getState(name);

    if (status === "recalculating") {
      switch (state) {
        case OutputStates.Initial:
        case OutputStates.Invalidated:
        case OutputStates.Unscheduled:
          this.#setState(name, OutputStates.Running);
          break;
        default:
          throw new Error(
            `Shiny server sent a message that the output '${name}' is recalculating,
            but the output is in an unexpected state of: '${state}'.`,
          );
      }
    }

    if (status === "recalculated") {
      switch (state) {
        case OutputStates.Running:
          this.#setState(name, OutputStates.Idle);
          break;
        default:
          throw new Error(
            `Shiny server sent a message that the output '${name}' has been recalculated,
            but the output is in an unexpected state of: '${state}'.`,
          );
      }
    }
  }

  #updateStateFromFlush(message: FlushMessage): void {
    for (const name in message.values) {
      this.#updateStateFromValueOrError(name, OutputStates.Value);
    }

    for (const name in message.errors) {
      this.#updateStateFromValueOrError(name, OutputStates.Error);
    }

    // Since req(F, cancelOutput = TRUE) doesn't send a message, we need to identify
    // the situation by looking for outputs that are still idle and move them to cancel.
    for (const [name, state] of this.outputStates) {
      switch (state) {
        case OutputStates.Idle:
          this.#setState(name, OutputStates.Cancel);
          break;
        case OutputStates.Initial:
          this.#setState(name, OutputStates.Unscheduled);
          break;
        case OutputStates.Unscheduled:
        case OutputStates.Value:
        case OutputStates.Error:
        case OutputStates.Cancel:
        case OutputStates.Persistent:
        case OutputStates.Invalidated: // If the output is suspended
          break;
        default:
          throw new Error(
            `Shiny server sent a flush message, and after processing the values and errors,
            the output '${name}' has an unexpected ending state of: '${state}'.`,
          );
      }
    }
  }

  #updateStateFromProgress(message: ProgressMessage): void {
    const { id, persistent } = message.progress.message;
    const state = this.#getState(id);
    if (persistent) {
      switch (state) {
        case OutputStates.Running:
          this.#setState(id, OutputStates.Persistent);
          break;
        default:
          throw new Error(
            `Shiny server has sent a 'persistent progress' message for ${id},
            but the output is in an unexpected state of: ${state}`,
          );
      }
    } else {
      switch (state) {
        case OutputStates.Value:
        case OutputStates.Error:
        case OutputStates.Cancel:
        case OutputStates.Persistent:
        case OutputStates.Idle:
        case OutputStates.Unscheduled:
          this.#setState(id, OutputStates.Invalidated);
          break;
        default:
          throw new Error(
            `Shiny server has sent a progress message for ${id},
            but the output is in an unexpected state of: ${state}`,
          );
      }
    }
  }

  // When receiving values/errors as part of a flush message, outputs should generally
  // be moving from Idle to Value/Error state.
  #updateStateFromValueOrError(
    name: string,
    type: OutputStates.Error | OutputStates.Value,
  ): void {
    const state = this.#getState(name);
    switch (state) {
      case OutputStates.Idle:
        this.#setState(name, type);
        break;
      default:
        throw new Error(
          `Shiny server has sent a ${type} for the output '${name}',
          but the output is in an unexpected state of: '${state}'.`,
        );
    }
  }

  #getState(name: string): OutputStates {
    return this.outputStates.get(name) ?? OutputStates.Unscheduled;
  }

  #setState(name: string, state: OutputStates): void {
    const oldRecalc = this.isRecalculating(name);
    this.outputStates.set(name, state);
    const newRecalc = this.isRecalculating(name);
    if (oldRecalc !== newRecalc) {
      this.changedOutputs.set(name, newRecalc);
    }
  }
}

// Type guards
function isRecalculatingMessage(x: Message): x is RecalculatingMessage {
  const m = x as RecalculatingMessage;
  return m.recalculating !== undefined;
}

function isFlushMessage(x: Message): x is FlushMessage {
  const m = x as FlushMessage;
  return m.values !== undefined && m.errors !== undefined;
}

function isProgressMessage(x: Message): x is ProgressMessage {
  const m = x as ProgressMessage;
  return m.progress !== undefined && m.progress.type === "binding";
}

export { OutputProgressReporter };
