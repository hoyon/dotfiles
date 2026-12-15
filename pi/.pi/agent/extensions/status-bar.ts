import { homedir } from 'node:os';
import { basename } from 'node:path';
import type { ExtensionAPI, ExtensionContext } from '@earendil-works/pi-coding-agent';
import { truncateToWidth, visibleWidth } from '@earendil-works/pi-tui';

function elapsed(start: number) {
  const min = Math.max(0, Math.floor((Date.now() - start) / 60000));
  return min < 60 ? `${min}m` : `${Math.floor(min / 60)}h ${min % 60}m`;
}

const gateway = 'vercel-ai-gateway';

function gatewaySpend(ctx: ExtensionContext) {
  let total = 0;
  for (const entry of ctx.sessionManager.getEntries()) {
    // Only include charges Pi can attribute to this provider.
    const record = entry.type === 'usage' ? entry :
      entry.type === 'message' && entry.message.role === 'assistant' ? entry.message : undefined;
    if (record?.provider === gateway) total += record.usage.cost.total;
  }
  return `Vercel ~$${total.toFixed(3)}`;
}

type LimitWindow = { used_percent: number; limit_window_seconds: number };

async function codexRemaining(ctx: ExtensionContext, signal: AbortSignal) {
  const token = (await ctx.modelRegistry.getProviderAuth('openai-codex'))?.auth.apiKey;
  if (!token || signal.aborted) return;
  // Use the same workspace as Pi's Codex requests. Never persist the token or response.
  const claims = JSON.parse(Buffer.from(token.split('.')[1], 'base64url').toString());
  const account = claims['https://api.openai.com/auth']?.chatgpt_account_id;
  if (!account) return;
  const response = await fetch('https://chatgpt.com/backend-api/wham/usage', {
    headers: { Authorization: `Bearer ${token}`, 'ChatGPT-Account-Id': account },
    redirect: 'error', signal: AbortSignal.any([signal, AbortSignal.timeout(8000)]),
  });
  if (!response.ok) return;
  const { rate_limit } = await response.json() as {
    rate_limit?: { primary_window?: LimitWindow; secondary_window?: LimitWindow };
  };
  const limits: number[] = [];
  for (const window of [rate_limit?.primary_window, rate_limit?.secondary_window]) {
    if (!window || !Number.isFinite(window.used_percent) || !(window.limit_window_seconds > 0)) continue;
    limits.push(Math.max(0, Math.min(100, 100 - window.used_percent)));
  }
  return limits.length ? `Codex ${Math.round(Math.min(...limits))}%` : undefined;
}

export default function (pi: ExtensionAPI) {
  let enabled = true;
  let refresh: (() => void) | undefined;
  let cleanup: (() => void) | undefined;
  let updateBilling: ((force?: boolean) => void) | undefined;

  function install(ctx: ExtensionContext) {
    if (ctx.mode !== 'tui') return;
    const start = Date.parse(ctx.sessionManager.getHeader()?.timestamp ?? '') || Date.now();
    const folder = ctx.cwd === homedir() ? '~' : basename(ctx.cwd).replace(/\p{Cc}/gu, '?') || '/';

    ctx.ui.setFooter((tui, theme, data) => {
      const controller = new AbortController();
      const { signal } = controller;
      let changes: number | undefined;
      let generation = 0;

      // Keep Git off the render path; never show a stale result after a branch switch.
      async function updateGit() {
        const id = ++generation;
        if (!data.getGitBranch() || !ctx.isProjectTrusted()) {
          changes = undefined;
          return;
        }
        const result = await pi.exec('git', [
          '--no-optional-locks', 'status', '--porcelain=v1', '--untracked-files=all',
        ], { cwd: ctx.cwd, timeout: 3000, maxBuffer: 2 ** 20, signal }).catch(() => undefined);
        if (signal.aborted || generation !== id) return;
        changes = result?.code === 0 ? result.stdout.split('\n').filter(Boolean).length : undefined;
        tui.requestRender();
      }

      let quota = 'Codex …';
      let nextCheck = 0;
      let checking = false;
      let lastLeaf: string | null | undefined;
      let spend = '';
      function usingCodex() {
        const model = ctx.model;
        return model?.provider === 'openai-codex' && ctx.modelRegistry.isUsingOAuth(model);
      }
      updateBilling = (force = false) => {
        if (!usingCodex() || checking || (!force && Date.now() < nextCheck)) return;
        checking = true;
        nextCheck = Date.now() + 120_000;
        codexRemaining(ctx, signal).catch(() => undefined).then(value => {
          checking = false;
          if (signal.aborted) return;
          quota = value ?? 'Codex —';
          tui.requestRender();
        });
      };
      function billingLabel() {
        if (usingCodex()) return quota;
        if (ctx.model?.provider !== gateway) return '';
        const leaf = ctx.sessionManager.getLeafId();
        if (leaf !== lastLeaf) {
          lastLeaf = leaf;
          spend = gatewaySpend(ctx);
        }
        return spend;
      }
      refresh = () => { void updateGit(); updateBilling?.(); };
      const unsubscribe = data.onBranchChange(() => {
        changes = undefined;
        tui.requestRender();
        void updateGit();
      });
      refresh();
      const timer = setInterval(() => {
        tui.requestRender();
        refresh?.();
      }, 30000);
      timer.unref();

      function dispose() {
        if (signal.aborted) return;
        controller.abort();
        clearInterval(timer);
        unsubscribe();
        refresh = cleanup = updateBilling = undefined;
      }
      cleanup = dispose;

      return {
        dispose,
        invalidate() {},
        render(width: number) {
          if (width <= 0) return [];
          const dim = (text: string) => theme.fg('dim', text);
          const sep = dim(' · ');
          const branch = data.getGitBranch();
          const git = branch ? theme.fg('muted', `  ⎇ ${branch}`) : '';
          const dirty = changes ? theme.fg('warning', ` ●${changes}`) : '';
          const left = theme.fg('accent', theme.bold(folder)) + git + dirty;

          const percent = ctx.getContextUsage()?.percent;
          const used = Math.round(percent ?? 0);
          const color = used >= 90 ? 'error' : used >= 70 ? 'warning' : 'success';
          const filled = Math.min(8, Math.max(0, Math.round(used * 8 / 100)));
          const meter = percent == null ? '' : theme.fg(color, '━'.repeat(filled)) + dim('─'.repeat(8 - filled)) + ' ';
          const usage = theme.fg(color, percent == null ? 'ctx —' : `ctx ${used}%`);
          const model = theme.fg('muted', ctx.model?.id ?? 'no model');
          const level = ctx.model?.reasoning ? sep + theme.fg('accent', pi.getThinkingLevel()) : '';
          const time = dim(elapsed(start));
          const options = [
            model + level + sep + meter + usage + sep + time,
            model + level + sep + usage,
            model + sep + usage,
          ];
          const reserve = Math.min(visibleWidth(left), Math.floor(width * 0.4));
          const billing = billingLabel();
          const extra = billing ? sep + theme.fg('accent', billing) : '';
          const fits = (s: string) => visibleWidth(s) + reserve + 2 <= width;
          const combined = options.map(s => s + extra).find(fits);
          const right = combined ?? options.find(fits) ?? usage;
          const room = width - visibleWidth(right);
          const label = room > 2 ? truncateToWidth(left, room - 2) : '';
          const gap = ' '.repeat(Math.max(0, room - visibleWidth(label)));
          const lines = [truncateToWidth(label + gap + right, width)];
          if (billing && !combined) lines.push(truncateToWidth(theme.fg('accent', billing), width));
          const statuses = [...data.getExtensionStatuses().values()].join(sep).replace(/[\r\n\t]+/g, ' ');
          if (statuses) lines.push(truncateToWidth(statuses, width));
          return lines;
        },
      };
    });
  }

  pi.on('session_start', (_, ctx) => install(ctx));
  pi.on('model_select', () => updateBilling?.(true));
  pi.on('agent_settled', () => refresh?.());
  pi.on('session_shutdown', () => cleanup?.());
  pi.registerCommand('footer', {
    description: 'Switch between the compact and default Pi footers',
    async handler(_, ctx) {
      if (ctx.mode !== 'tui') return;
      enabled = !enabled;
      if (enabled) install(ctx);
      else ctx.ui.setFooter(undefined);
    },
  });
}
