// ensure-user-query — pi extension
//
// WHY THIS EXISTS
// Ollama's Qwen3.8 (the qwen35 "38" renderer) rejects any /chat/completions
// request that contains no non-tool user message, with:
//     HTTP 500  {"error":{"message":"no user query found in messages",...}}
// and there is no retry. pi can legitimately reach such a request: the original
// user task gets compacted away (or a session is degenerate system-only), leaving
// a context of [system, assistant, tool, ...] with zero user messages. Other
// qwen variants and other providers do not have this rule, which is why the same
// session sometimes works and sometimes dies.
//
// WHAT THIS DOES
// It is the last line of defense, right before the request is sent: if a chat
// request has no user message, it appends one so the request is valid and the
// run continues instead of dying. For any request that already carries a user
// message (the normal case) it is a complete no-op and returns the payload
// unchanged.
//
// OPT-OUT / DEBUG
//   PI_ENSURE_USER_QUERY=0        disable the extension entirely
//   PI_ENSURE_USER_QUERY_DEBUG=1  log each injection to /tmp/ensure-user-query.log

const INJECTED_MESSAGE = { role: "user", content: "Please continue the task." };

// A user message that is actually a tool response (wrapped in the qwen
// tool_response markers) does not satisfy the "user query" rule. In pi's OpenAI
// payload tool results are role "tool", so this is defensive, not the common path.
function contentIsToolResponse(content) {
  if (typeof content !== "string") return false;
  const t = content.trim();
  return t.startsWith("<tool_response>") && t.endsWith("</tool_response>");
}

function hasUserQuery(messages) {
  for (const m of messages) {
    if (!m || m.role !== "user") continue;
    // Any user message that is not a tool_response counts as a user query (the
    // qwen35 validator only excludes tool_response-wrapped content).
    if (!contentIsToolResponse(m.content)) return true;
  }
  return false;
}

module.exports = function (pi) {
  if (process.env.PI_ENSURE_USER_QUERY === "0") return;

  pi.on("before_provider_request", (event) => {
    const payload = event && event.payload;
    if (!payload || !Array.isArray(payload.messages)) return; // not a chat request
    if (hasUserQuery(payload.messages)) return;               // already valid

    const patched = { ...payload, messages: [...payload.messages, INJECTED_MESSAGE] };

    if (process.env.PI_ENSURE_USER_QUERY_DEBUG) {
      try {
        require("node:fs").appendFileSync(
          "/tmp/ensure-user-query.log",
          `${new Date().toISOString()} injected user message (model=${payload.model}, prior msgs=${payload.messages.length})\n`
        );
      } catch {
        /* logging is best-effort */
      }
    }
    return patched;
  });
};
