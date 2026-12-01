import { afterEach, beforeEach, expect, test, vi } from 'vitest';
import { QueryBuilderComponent } from '../src/query-editor/query-builder';

const settle = async () => { for (let i = 0; i < 12; i++) await Promise.resolve(); };
const mount = () => {
  const editor = Object.assign(document.createElement('div'), { id: 'filterElement', getValue: vi.fn(() => 'summarize count()') });
  document.body.append(editor);
  const builder = new QueryBuilderComponent();
  document.body.append(builder);
  return { editor, builder };
};

beforeEach(() => { vi.useFakeTimers(); });
afterEach(() => { document.body.replaceChildren(); vi.useRealTimers(); });

test('rapid reconnect installs one listener on the current query editor', async () => {
  const { editor, builder } = mount();
  await builder.updateComplete;
  await settle();
  for (let i = 0; i < 3; i++) {
    builder.remove();
    document.body.append(builder);
  }
  await settle();
  editor.getValue.mockClear();
  editor.dispatchEvent(new CustomEvent('update-query'));
  expect(editor.getValue).toHaveBeenCalledOnce();
  builder.remove();
  editor.getValue.mockClear();
  editor.dispatchEvent(new CustomEvent('update-query'));
  expect(editor.getValue).not.toHaveBeenCalled();
});

test('reconnect before the first render installs one query listener', async () => {
  const { editor, builder } = mount();
  builder.remove();
  document.body.append(builder);
  await builder.updateComplete;
  await settle();
  editor.getValue.mockClear();
  editor.dispatchEvent(new CustomEvent('update-query'));
  expect(editor.getValue).toHaveBeenCalledOnce();
});
