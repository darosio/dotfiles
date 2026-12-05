// opencode v2 (Effect-based) port of the pi ensure-user-query extension.
//
// Ollama's Qwen3.8 renderer (qwen35Renderer38) 500s with
//   "no user query found in messages"
// when a /chat/completions request has no "user" message. opencode's context
// builder can produce such a request (e.g. after compaction), so inject one.
//
// Uses the session "http.request" hook, which fires BEFORE the request is sent
// on the actual request. We read the body; if there is no "user" message we
// append one and replace event.request with the rewritten request.
//
// Verified: replacing event.request is honored (a bogus model name injected
// here was sent to Ollama and rejected, proving the mutation takes effect).
//
// Env:
//   EUQ_OPENCODE=0   disable
//   EUQ_DEBUG=1      log noop/inject decisions to /tmp/euq-opencode.log
import { appendFileSync } from "node:fs";
const trace = (m: string) => {
  if (process.env.EUQ_DEBUG !== "1") return;
  try { appendFileSync("/tmp/euq-opencode.log", new Date().toISOString() + " " + m + "\n"); } catch { /* ignore */ }
};
const FALLBACK = "(automated) The prior turn ended with tool results and no new instruction. If the task is complete, summarize the result; otherwise continue it.";
export default {
  id: "ensure-user-query",
  setup(ctx: any) {
    if (process.env.EUQ_OPENCODE === "0") return;
    ctx.session.hook("http.request", async (event: any) => {
      try {
        const req = event?.request;
        if (!req) return;
        let body: any;
        try { body = JSON.parse(await req.clone().text()); } catch { return; }
        if (!body || !Array.isArray(body.messages)) return;
        const hasUser = body.messages.some((m: any) => m?.role === "user");
        if (!process.env.EUQ_FORCE && hasUser) { trace("noop kind=" + event.kind); return; }
        body.messages = [...body.messages, { role: "user", content: FALLBACK }];
        const headers = new Headers(req.headers);
        headers.set("content-type", "application/json");
        event.request = new Request(req, { method: req.method, headers, body: JSON.stringify(body) });
        trace("INJECTED kind=" + event.kind);
      } catch (e: any) {
        trace("ERR " + (e?.message ?? String(e)));
      }
    });
  }
};
