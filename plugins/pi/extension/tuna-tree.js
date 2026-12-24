// Pi's RPC mode can neither move in a session's tree nor label it, so
// Tuna loads this command and calls it with a prompt. A failure reaches
// Tuna as an extension_error.
const said = new Set(["message", "custom_message", "compaction", "branch_summary"]);

export default function (pi) {
  pi.registerCommand("tuna-tree", {
    description: "Moves in the session's tree and labels it, for Tuna",
    handler: async (args, ctx) => {
      const request = JSON.parse(args);
      if (request.action === "label") {
        pi.setLabel(request.id, request.label ?? undefined);
        return;
      }
      // Extensions and settings write entries of their own after the last
      // thing said, which is no reason to refuse a move.
      const standing = (id) => {
        let entry = id ? ctx.sessionManager.getEntry(id) : undefined;
        while (entry && !said.has(entry.type)) {
          entry = entry.parentId ? ctx.sessionManager.getEntry(entry.parentId) : undefined;
        }
        return entry?.id;
      };
      if (standing(ctx.sessionManager.getLeafId()) !== standing(request.from)) {
        throw new Error("the session has gone on since");
      }
      const result = await ctx.navigateTree(request.id, {
        summarize: request.summarize,
        customInstructions: request.instructions ?? undefined,
      });
      if (result.cancelled) throw new Error("the move was stopped");
      // Pi goes to the place before an extension's message, as before one of
      // the user's, so what it said is said again there, asking for no turn.
      const target = ctx.sessionManager.getEntry(request.id);
      if (target.type === "custom_message") {
        const { customType, content, display, details } = target;
        pi.sendMessage({ customType, content, display, details }, { triggerTurn: false });
      } else if (request.note) {
        // A bare move is written nowhere, and a Pi started anew goes to the
        // last entry of its file.
        pi.appendEntry("tuna-tree");
      }
    },
  });
}
