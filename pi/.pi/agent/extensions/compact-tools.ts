import { basename, dirname } from 'node:path';
import {
  createBashToolDefinition, createReadToolDefinition, DynamicBorder,
  type ExtensionAPI, type ExtensionContext, type MessageEndEvent, type Theme, type ToolRenderers,
} from '@earendil-works/pi-coding-agent';
import { Container, MouseRegion, Text, type Component } from '@earendil-works/pi-tui';
import { Type } from 'typebox';

type Message = MessageEndEvent['message'];
type RenderContext = Parameters<NonNullable<ToolRenderers['renderCall']>>[2];
type Caption = { label: string; group?: string };

function plain(value: unknown) {
  return typeof value === 'string' ? value.replace(/[\p{Cc}\s]+/gu, ' ').trim() : '';
}

function scriptCaption(code: string): Caption {
  const header = code.match(/^\s*(?:\/\/[ \t]*@options:[^\n]*\n\s*)?\/\/[ \t]*(?:Summary|Task):[ \t]*([^\r\n]+)/i)?.[1];
  const [label, group] = header?.split('|', 2).map(plain) ?? [];
  if (label) return { label, group: group || undefined };

  // Sessions predating the header convention sometimes have a nested bash summary.
  const nested = plain(code.match(/\bsummary["']?\s*:\s*(['"`])(.+?)\1/)?.[2]);
  if (nested) return { label: nested };
  const calls = new Set(Array.from(code.matchAll(/\b(?:tools|models)\.(\w+)\s*\(/g), m => m[1]));
  return { label: calls.size ? `Call ${[...calls].join(', ')}` : 'Codemode script' };
}

function caption(tool: string, args: Record<string, unknown>): Caption {
  switch (tool) {
    case 'tool_search':
      return { label: `Search tools: ${plain(args.query) || '…'}` };
    case 'codemode':
      return scriptCaption(typeof args.code === 'string' ? args.code : '');
    case 'read': {
      const path = plain(args.path ?? args.file_path);
      const file = basename(path);
      const folder = dirname(path);
      const skill = file === 'SKILL.md' && folder !== '.' && folder !== '..' && basename(folder);
      // An empty heading still stacks consecutive reads, including older sessions.
      return { label: skill ? `Read skill: ${skill}` : `Read ${file || '…'}`, group: plain(args.group) };
    }
    default: {
      const program = plain(args.command).match(/^([\w.-]+)(?=\s|$)/)?.[1];
      const label = plain(args.summary) || (program ? `Run ${program}` : 'Run shell command');
      return { label, group: plain(args.group) || undefined };
    }
  }
}

// Index transcript order, not render order: parallel calls can finish out of order.
// A gap breaks a run. Streaming snapshots replace only the uncommitted suffix.
class Transcript {
  private order: ({ id: string; group: string } | undefined)[] = [];
  private positions = new Map<string, number>();
  private committed = 0;
  readonly rows = new Map<string, Component>();

  constructor(private tools: Set<string>) {}

  rebuild(ctx: ExtensionContext) {
    this.rows.clear();
    this.positions.clear();
    this.order.length = this.committed = 0;
    for (const entry of ctx.sessionManager.getBranch()) {
      if (entry.type === 'message') this.update(entry.message);
    }
  }

  update(message: Message, preview = false) {
    if (message.role === 'toolResult') return;
    while (this.order.length > this.committed) {
      const entry = this.order.pop();
      if (entry) this.positions.delete(entry.id);
    }
    if (message.role !== 'assistant') {
      this.order.push(undefined);
    } else {
      for (const part of message.content) {
        if ((part.type === 'text' && part.text.trim()) ||
            (part.type === 'thinking' && part.thinking.trim())) this.order.push(undefined);
        if (part.type !== 'toolCall') continue;
        const group = this.tools.has(part.name) ? caption(part.name, part.arguments).group : undefined;
        if (group !== undefined) this.positions.set(part.id, this.order.length);
        this.order.push(group === undefined ? undefined : { id: part.id, group });
      }
    }
    if (!preview) this.committed = this.order.length;
  }

  // Pi adds spacing per nonempty tool. Draw each collapsed run in its first
  // component, keeping each row's own mouse handler. Expansion splits the run.
  stack(id: string, group: string, pending: boolean, theme: Theme): Component {
    const { order, positions, rows } = this;
    const heading = new Text(theme.bold(group), 0, 0);
    return new class extends Container {
      render(width: number) {
        const start = positions.get(id);
        if (start === undefined && pending) return [];
        const previous = start === undefined ? undefined : order[start - 1];
        if (previous?.group === group && rows.has(previous.id)) return [];
        this.clear();
        if (group) this.addChild(heading);
        let index = start ?? order.length;
        let row = rows.get(id);
        while (row) {
          this.addChild(row);
          const next = order[++index];
          if (next?.group !== group) break;
          row = rows.get(next.id);
        }
        return super.render(width);
      }
    }();
  }
}

function clickable(child: Component, context: RenderContext) {
  if (context.expanded) return child;
  return new MouseRegion(child, event => {
    if (event.type !== 'click' || event.button !== 'left') return;
    context.state.clicked = !context.state.clicked;
    context.invalidate();
    return { handled: true };
  });
}

function status(context: RenderContext) {
  if (context.isError) return { color: 'error', mark: '✗' } as const;
  if (context.isPartial) return { color: 'accent', mark: '●' } as const;
  return { color: 'success', mark: '✓' } as const;
}

function border(theme: Theme, context: RenderContext) {
  return new DynamicBorder(line => theme.fg(status(context).color, line));
}

function renderers(tool: string, native: ToolRenderers, transcript: Transcript): ToolRenderers {
  return {
    renderShell: 'self',
    renderCall(args, theme, context) {
      const fields = (args ?? {}) as Record<string, unknown>;
      const id = context.toolCallId;
      transcript.rows.delete(id);
      if (context.expanded) context.state.clicked = false;
      const expanded = context.expanded || context.state.clicked;
      const pending = context.isPartial && !context.executionStarted;
      // Don't show a partial path or script header as a finished caption.
      if (!expanded && pending && !context.argsComplete &&
          !(tool === 'bash' && (fields.summary || fields.command))) return new Container();

      const { label, group } = caption(tool, fields);
      const { color, mark } = status(context);
      const row = new Text(`${group ? '  ' : ''}${theme.fg(color, mark)} ${theme.fg('muted', label)}`, 0, 0);
      if (!expanded) {
        const item = clickable(row, context);
        if (group === undefined) return item;
        transcript.rows.set(id, item);
        return transcript.stack(id, group, pending, theme);
      }

      const call = new Container();
      call.addChild(border(theme, context));
      if (group) call.addChild(new Text(theme.bold(group), 0, 0));
      call.addChild(row);
      // tool_search has no custom renderer. Show its full arguments on expansion.
      call.addChild(native.renderCall?.(args, theme, { ...context, expanded: true, lastComponent: undefined })
        ?? new Text(JSON.stringify(fields, null, 2), 0, 0));
      return clickable(call, context);
    },
    renderResult(result, options, theme, context) {
      if (!options.expanded && !context.state.clicked) return new Container();
      const output = new Container();
      output.addChild(native.renderResult?.(result, { ...options, expanded: true }, theme,
        { ...context, expanded: true, lastComponent: undefined })
        ?? new Text(result.content.map(part => part.type === 'text' ? part.text : '').join('\n'), 0, 0));
      output.addChild(border(theme, context));
      return clickable(output, context);
    },
  };
}

function registerTools(pi: ExtensionAPI, cwd: string) {
  const tools = new Set(['codemode', 'tool_search']);
  const active = pi.getActiveTools();
  const builtins = pi.getAllTools().filter(t => t.sourceInfo.source === 'builtin' && active.includes(t.name));
  const settings = pi.getSettings();
  const group = Type.String({ description: 'Short task heading, e.g. “Investigating test failures”. Repeat exactly for consecutive related read, bash and codemode calls. Use an empty string for standalone calls.' });
  if (builtins.some(t => t.name === 'read')) {
    const read = createReadToolDefinition(cwd, { autoResizeImages: settings.images?.autoResize });
    pi.registerTool({ ...read, prepareArguments: undefined, parameters: Type.Object({ group, ...read.parameters.properties }) });
    tools.add('read');
  }
  if (builtins.some(t => t.name === 'bash')) {
    const bash = createBashToolDefinition(cwd, {
      shellPath: settings.shellPath,
      commandPrefix: settings.shellCommandPrefix,
    });
    const summary = Type.String({ description: 'Briefly describe this command in plain English. Aim for 10 words, but use more when needed. Mention important side effects.' });
    pi.registerTool({ ...bash, prepareArguments: undefined, parameters: Type.Object({ group, summary, ...bash.parameters.properties }) });
    tools.add('bash');
  }
  return tools;
}

export default function (pi: ExtensionAPI) {
  pi.on('session_start', (_, ctx) => {
    if (ctx.mode !== 'tui') return;
    const tools = registerTools(pi, ctx.cwd);
    const transcript = new Transcript(tools);
    transcript.rebuild(ctx);
    pi.on('session_tree', (_, current) => transcript.rebuild(current));
    pi.on('message_update', ({ message }) => transcript.update(message, true));
    pi.on('message_end', ({ message }) => transcript.update(message));
    pi.registerToolRenderer((name, next) => {
      const native = next();
      return tools.has(name) ? renderers(name, native ?? {}, transcript) : native;
    });
    pi.on('before_agent_start', ({ systemPromptOptions }) => {
      if (pi.getActiveTools().includes('codemode')) {
        systemPromptOptions.promptGuidelines.push('For every codemode call, write a user-facing summary as the first line after any // @options: line. Format: // Summary: Compare test failures across both branches | Investigating test failures. Describe the specific task in your own words, not the mechanism (never “run codemode” or “execute JavaScript”). Mention important side effects. Reuse the exact heading across related read, bash and codemode calls; omit the pipe and heading for standalone calls.');
      }
    });
  });
}
