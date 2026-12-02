// Dashboard YAML import/export.
//
// This is the escape hatch for the whole dashboard: export, edit by hand or in git,
// import back. A round-trip that mangles the text loses a dashboard someone built, and
// both helpers are reachable from inline hyperscript, so a throw here is an uncaught
// listener error rather than anything the user sees.
import { describe, test, expect, vi, beforeEach, afterEach } from 'vitest';
import { YamlEditorComponent, yamlEditorExport, yamlEditorImport } from '../src/yaml-editor';

const YAML = 'title: Overview\nwidgets:\n  - type: timeseries\n    title: Traffic\n';

let downloads: { name: string; body: string }[];
let revoked: string[];
let objectUrls: Map<string, Blob>;

const fakeFile = (text: string) => ({ text: async () => text }) as File;

beforeEach(() => {
  downloads = [];
  revoked = [];
  objectUrls = new Map();
  let n = 0;
  (URL as any).createObjectURL = (blob: Blob) => {
    const url = `blob:fake/${n++}`;
    objectUrls.set(url, blob);
    return url;
  };
  (URL as any).revokeObjectURL = (url: string) => revoked.push(url);
  // jsdom does not implement navigation, so capture the click instead of following it.
  vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(function (this: HTMLAnchorElement) {
    const blob = objectUrls.get(this.href);
    downloads.push({ name: this.download, body: blob ? (blob as any)[Symbol.for('body')] ?? '' : '' });
  });
});

afterEach(() => {
  document.body.replaceChildren();
  vi.restoreAllMocks();
  delete (window as any).yamlEditor;
});

const mount = async (element = document.createElement('yaml-editor') as YamlEditorComponent) => {
  document.body.append(element);
  await element.updateComplete;
  await new Promise(requestAnimationFrame);
  return element;
};

const withEditor = async (initial = '') => {
  const element = document.createElement('yaml-editor') as YamlEditorComponent;
  element.setAttribute('data-initial-value', initial);
  return mount(element);
};

describe('exporting', () => {
  test('downloads the editor contents under the requested filename', async () => {
    await withEditor(YAML);

    yamlEditorExport('my-dashboard.yaml');

    expect(downloads).toHaveLength(1);
    expect(downloads[0].name).toBe('my-dashboard.yaml');
    expect(await objectUrls.get([...objectUrls.keys()][0])!.text()).toBe(YAML);
  });

  test('defaults to dashboard.yaml', async () => {
    await withEditor(YAML);
    yamlEditorExport();
    expect(downloads[0].name).toBe('dashboard.yaml');
  });

  test('serves the file as YAML so the browser does not rename it to .txt', async () => {
    await withEditor(YAML);
    yamlEditorExport();
    expect([...objectUrls.values()][0].type).toBe('application/x-yaml');
  });

  test('releases the object URL rather than leaking it for the life of the tab', async () => {
    await withEditor(YAML);
    yamlEditorExport();
    expect(revoked).toHaveLength(1);
  });

  test('an empty or missing editor exports nothing instead of an empty file', async () => {
    await withEditor('');
    yamlEditorExport();
    expect(downloads).toHaveLength(0);

    delete (window as any).yamlEditor;
    expect(() => yamlEditorExport()).not.toThrow();
    expect(downloads).toHaveLength(0);
  });
});

describe('importing', () => {
  test('replaces the editor contents with the file, byte for byte', async () => {
    const editor = await withEditor('title: Old\n');

    await yamlEditorImport(fakeFile(YAML));

    expect(editor.getValue()).toBe(YAML);
  });

  test('a file with no trailing newline or with CRLF is not silently rewritten', async () => {
    const editor = await withEditor();
    await yamlEditorImport(fakeFile('title: A'));
    expect(editor.getValue()).toBe('title: A');

    await yamlEditorImport(fakeFile('title: A\r\nwidgets: []\r\n'));
    expect(editor.getValue()).toBe('title: A\r\nwidgets: []\r\n');
  });

  // Reachable from inline hyperscript (a cancelled file picker), so it must not throw.
  test('no file selected is a no-op', async () => {
    const editor = await withEditor(YAML);
    await expect(yamlEditorImport(undefined as unknown as File)).resolves.toBeUndefined();
    expect(editor.getValue()).toBe(YAML);
  });

  test('importing before the editor has mounted does not throw', async () => {
    delete (window as any).yamlEditor;
    await expect(yamlEditorImport(fakeFile(YAML))).resolves.toBeUndefined();
  });
});

describe('round-trip', () => {
  test('export then import returns the identical document', async () => {
    const editor = await withEditor(YAML);

    yamlEditorExport();
    const exported = await [...objectUrls.values()][0].text();
    editor.getValue(); // sanity: still the original
    await yamlEditorImport(fakeFile(exported));

    expect(editor.getValue()).toBe(YAML);
  });
});

describe('lifetimes', () => {
  test('a retired mount frame cannot initialize a removed or reconnected editor', async () => {
    let frame!: FrameRequestCallback;
    vi.spyOn(window, 'requestAnimationFrame').mockImplementation(callback => { frame = callback; return 1; });
    vi.spyOn(window, 'cancelAnimationFrame').mockImplementation(() => {});
    const element = document.createElement('yaml-editor') as YamlEditorComponent;
    document.body.append(element);
    await element.updateComplete;
    const retired = frame;
    element.remove();
    retired(0);
    expect(element.querySelector('.monaco-editor')).toBeNull();
    expect(window.yamlEditor).not.toBe(element);
    document.body.append(element);
    await element.updateComplete;
    retired(0);
    expect(element.querySelector('.monaco-editor')).toBeNull();
    frame(0);
    expect(element.querySelectorAll('.monaco-editor')).toHaveLength(1);
  });

  test('reconnecting the YAML editor restores one editor with the current edits', async () => {
    const element = await mount();
    element.setValue('title: Unsaved edits\n');
    element.remove();
    await mount(element);
    expect(element.querySelectorAll('.monaco-editor')).toHaveLength(1);
    expect(element.getValue()).toBe('title: Unsaved edits\n');
    expect(window.yamlEditor).toBe(element);
  });

  test.each([false, true])('an import cannot overwrite a replacement lifetime (same element: %s)', async sameElement => {
    const original = await mount();
    let finish!: (text: string) => void;
    const pending = yamlEditorImport({ text: () => new Promise<string>(resolve => { finish = resolve; }) } as File);
    original.remove();
    const replacement = await mount(sameElement ? original : undefined);
    replacement.setValue('title: New edits\n');
    finish('title: Retired import\n');
    await pending;
    expect(replacement.getValue()).toBe('title: New edits\n');
  });

  test('a late file read cannot replace a newer import', async () => {
    const element = await mount();
    let finish!: (value: string) => void;
    const retired = yamlEditorImport({ text: () => new Promise<string>(resolve => { finish = resolve; }) } as File);
    await yamlEditorImport({ text: async () => 'title: Latest import\n' } as File);
    finish('title: Older import\n');
    await retired;
    expect(element.getValue()).toBe('title: Latest import\n');
  });
});
