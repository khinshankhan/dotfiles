// rex-resume.js -- opencode TUI plugin: tell Rex which session this pane shows
// (OSC 7577), for resume after a restart and for `rexctl session`.

import { createHash } from "node:crypto";

const POLL_MS = 500;

const b64 = (value) => Buffer.from(value).toString("base64");

// sessionID undefined clears the pane's record
function report(sessionID) {
  const body = [
    `pid=${process.pid}`,
    `time=${Math.floor(Date.now() / 1000)}`,
    sessionID
      ? `argv=${["opencode", "--session", sessionID].map(b64).join(",")}:cwd=${b64(process.cwd())}`
      : "clear=1",
  ].join(":");
  const mac = createHash("sha256").update(`${body}:${process.env.OSC7577_TOKEN}`).digest("hex");
  process.stdout.write(`\x1b]7577;${body}:mac=${mac}\x1b\\`);
}

// report each change of the shown session; returns the cleanup
function watch(current) {
  if (!process.env.OSC7577_TOKEN) return () => {};
  let shown;
  const sync = () => {
    const sessionID = current();
    if (sessionID === shown) return;
    shown = sessionID;
    report(sessionID);
  };
  sync();
  const poll = setInterval(sync, POLL_MS);
  return () => {
    clearInterval(poll);
    if (shown) report(undefined);
  };
}

export default {
  id: "rex-resume",
  // v1
  tui: async (api) => {
    const stop = watch(() => {
      const route = api.route.current;
      return route?.name === "session" ? route.params?.sessionID : undefined;
    });
    api.lifecycle.onDispose(stop);
  },
  // v2
  setup: (context) =>
    watch(() => {
      const route = context.ui.router.current();
      return route.type === "session" ? route.sessionID : undefined;
    }),
};
