import { afterEach, beforeEach, expect, test, vi } from 'vitest';

const { builders, CrepeBuilder } = vi.hoisted(() => {
  class Builder {
    resolve!: () => void;
    reject!: (error: Error) => void;
    pending = new Promise<void>((resolve, reject) => { this.resolve = resolve; this.reject = reject; });
    editor = { config: vi.fn(), action: vi.fn(() => ({ eq: () => true })) };
    destroy = vi.fn(async () => {});
    constructor() { builders.push(this); }
    addFeature() { return this; }
    create() { return this.pending; }
  }
  const builders: Builder[] = [];
  return { builders, CrepeBuilder: Builder };
});
vi.mock('@milkdown/crepe/builder', () => ({ CrepeBuilder }));

import '../src/wiki-editor';

const settle = async () => { for (let i = 0; i < 5; i++) await Promise.resolve(); };
const mount = () => {
  const form = document.createElement('form');
  form.innerHTML = '<wiki-editor><textarea required>Original Markdown</textarea><div data-rich-editor hidden></div><div data-editor-controls hidden><select data-editor-mode><option value="source">Markdown</option><option value="rich">Rich text</option></select></div><span data-editor-status></span></wiki-editor>';
  document.body.append(form);
  const element = form.querySelector('wiki-editor') as HTMLElement;
  return { form, element, source: form.querySelector('textarea')!, root: form.querySelector<HTMLElement>('[data-rich-editor]')!, controls: form.querySelector<HTMLElement>('[data-editor-controls]')! };
};

beforeEach(() => { builders.length = 0; });
afterEach(() => { document.body.replaceChildren(); });

test('retired startup failure cannot replace a reconnected editor with Markdown fallback', async () => {
  const fixture = mount();
  const retired = builders[0];
  fixture.element.remove();
  fixture.form.append(fixture.element);
  builders[1].resolve();
  await settle();
  expect(fixture.element.dataset.mode).toBe('rich');
  retired.reject(new Error('retired startup failed'));
  await settle();
  expect(fixture.element.dataset.mode).toBe('rich');
  expect(fixture.source.required).toBe(false);
  expect(fixture.controls.hidden).toBe(false);
  expect(retired.destroy).toHaveBeenCalledOnce();
  expect(builders[1].destroy).not.toHaveBeenCalled();
});

test('disconnect restores usable Markdown while the next editor is starting', async () => {
  const fixture = mount();
  builders[0].resolve();
  await settle();
  fixture.element.remove();
  fixture.form.append(fixture.element);
  expect(fixture.element.dataset.mode).toBe('source');
  expect(fixture.source.required).toBe(true);
  expect(fixture.root.hidden).toBe(true);
  expect(fixture.controls.hidden).toBe(true);
  expect(builders[0].destroy).toHaveBeenCalledOnce();
});

test('retired successful startup destroys only its own editor', async () => {
  const fixture = mount();
  fixture.element.remove();
  fixture.form.append(fixture.element);
  builders[1].resolve();
  await settle();
  builders[0].resolve();
  await settle();
  expect(builders[0].destroy).toHaveBeenCalledOnce();
  expect(builders[1].destroy).not.toHaveBeenCalled();
  expect(fixture.element.dataset.mode).toBe('rich');
});

test('current failure retains Markdown and a new mount clears the old failure message', async () => {
  const fixture = mount();
  builders[0].reject(new Error('startup failed'));
  await settle();
  const status = fixture.element.querySelector('[data-editor-status]')!;
  expect(status.textContent).toContain('could not load');
  expect(fixture.source.value).toBe('Original Markdown');
  expect(fixture.source.required).toBe(true);
  expect(builders[0].destroy).toHaveBeenCalledOnce();
  fixture.element.remove();
  fixture.form.append(fixture.element);
  builders[1].resolve();
  await settle();
  expect(status.textContent).toBe('');
  expect(fixture.element.dataset.mode).toBe('rich');
});
