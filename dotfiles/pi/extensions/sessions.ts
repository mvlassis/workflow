import { SessionManager, type ExtensionAPI } from "@earendil-works/pi-coding-agent";

// /sessions [all] [filter]  -> pick a saved session and switch to it
export default function (pi: ExtensionAPI) {
  pi.registerCommand("sessions", {
    description: "List saved sessions and restore one (/sessions [all] [filter])",
    handler: async (args, ctx) => {
      const words = (args || "").trim().split(/\s+/).filter(Boolean);
      const all = words[0] === "all";
      const filter = (all ? words.slice(1) : words).join(" ").toLowerCase();

      let sessions = all ? await SessionManager.listAll() : await SessionManager.list(ctx.cwd);
      if (filter) sessions = sessions.filter((s) => `${s.name ?? ""} ${s.allMessagesText}`.toLowerCase().includes(filter));
      sessions.sort((a, b) => b.modified.getTime() - a.modified.getTime());
      sessions = sessions.slice(0, 50);
      if (!sessions.length) return ctx.ui.notify("No sessions found", "info");

      const clip = (t: string, n: number) => (t.length > n ? t.slice(0, n - 1) + "…" : t).padEnd(n);
      const cwdW = all ? Math.min(40, Math.max(...sessions.map((s) => (s.cwd || "").length))) : 0;
      const msgW = String(Math.max(...sessions.map((s) => s.messageCount))).length;
      const labels = sessions.map((s) => {
        const title = (s.name || s.firstMessage || "(empty)").replace(/\s+/g, " ");
        const d = s.modified.toISOString().slice(0, 16).replace("T", " ");
        const msgs = String(s.messageCount).padStart(msgW) + " msgs";
        return [d, msgs, ...(all ? [clip(s.cwd || "", cwdW)] : []), clip(title, 60), s.id.slice(0, 8)].join(" │ ");
      });
      const choice = await ctx.ui.select("Restore session:", labels);
      if (!choice) return;
      const target = sessions[labels.indexOf(choice)];
      await ctx.switchSession(target.path, {
        withSession: async (c) => c.ui.notify(`Switched to ${target.id.slice(0, 8)}`, "info"),
      });
    },
  });
}
