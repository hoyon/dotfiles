// Run with node --experimental-transform-types from a Pi installation's package directory.
import assert from 'node:assert/strict';
import { registerHooks } from 'node:module';
import { pathToFileURL } from 'node:url';
import test from 'node:test';

registerHooks({
  resolve(name, context, next) {
    if (name.startsWith('@earendil-works/') || name === 'typebox') {
      return next(name, { ...context, parentURL: pathToFileURL(process.cwd() + '/package.json').href });
    }
    return next(name, context);
  },
});
const { default: compactTools } = await import('./.pi/agent/extensions/compact-tools.ts');

function render(thinking, replay) {
  const handlers = {};
  let renderer;
  compactTools({
    on: (event, fn) => { handlers[event] = fn; },
    getActiveTools: () => [], getAllTools: () => [], getSettings: () => ({}),
    registerToolRenderer: resolve => { renderer = resolve('codemode', () => ({})); },
  });
  const messages = ['First', 'Second'].map((id, i) => ({ role: 'assistant', content: [
    ...(i ? [{ type: 'thinking', thinking }] : []),
    { type: 'toolCall', id, name: 'codemode', arguments: { code: `// Summary: ${id} | Task` } },
  ] }));
  handlers.session_start({}, { mode: 'tui', sessionManager: {
    getBranch: () => replay ? messages.map(message => ({ type: 'message', message })) : [],
  } });
  const calls = messages.map(message => {
    if (!replay) handlers.message_end({ message });
    const call = message.content.at(-1);
    return renderer.renderCall(call.arguments, { bold: s => s, fg: (_, s) => s }, { toolCallId: call.id, state: {} });
  });
  return calls.map(call => call.render(80).map(line => line.trim()));
}

for (const replay of [false, true]) {
  test(`thinking stays between grouped calls (${replay ? 'replay' : 'live'})`, () => {
    assert.deepEqual(render('Inspecting buttons', replay), [['Task', '✓ First'], ['Task', '✓ Second']]);
    assert.deepEqual(render('  ', replay), [['Task', '✓ First', '✓ Second'], []]);
  });
}
