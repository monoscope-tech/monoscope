import { LitElement, html } from 'lit';
import { customElement, query } from 'lit/decorators.js';
import type * as Monaco from 'monaco-editor';
import * as monacoInstance from 'monaco-editor/editor/editor.api.js';
import EditorWorker from 'monaco-editor/editor/editor.worker.js?worker';
import { conf, language } from 'monaco-editor/languages/definitions/yaml/yaml.js';
import { isDarkTheme } from './colorMapping';
(self as any).MonacoEnvironment ||= { getWorker: () => new EditorWorker() };
monacoInstance.languages.register({ id: 'yaml' });
monacoInstance.languages.setMonarchTokensProvider('yaml', language as Monaco.languages.IMonarchLanguage);
monacoInstance.languages.setLanguageConfiguration('yaml', conf as Monaco.languages.LanguageConfiguration);



declare global {
  interface Window {
    yamlEditor: YamlEditorComponent | null;
  }
}

type EditorState =
  | { kind: 'disconnected' }
  | { kind: 'waiting' }
  | { kind: 'scheduled'; frame: number }
  | { kind: 'ready'; editor: Monaco.editor.IStandaloneCodeEditor; observer: MutationObserver; importing?: Promise<string> };

@customElement('yaml-editor')
export class YamlEditorComponent extends LitElement {
  // Disable Shadow DOM so Monaco styles work correctly
  protected createRenderRoot = () => this;

  @query('.yaml-editor-container') private container!: HTMLDivElement;
  private state: EditorState = { kind: 'disconnected' };
  private value?: string;

  getValue(): string {
    return this.state.kind === 'ready' ? this.state.editor.getValue() : this.value ?? '';
  }

  setValue(value: string): void {
    this.value = value;
    if (this.state.kind === 'ready') this.state.editor.setValue(value);
  }

  connectedCallback(): void {
    super.connectedCallback();
    const waiting: EditorState = { kind: 'waiting' };
    this.state = waiting;
    void this.updateComplete.then(() => {
      if (this.state !== waiting) return;
      const scheduled: EditorState = { kind: 'scheduled', frame: requestAnimationFrame(() => {
        if (this.state === scheduled) this.initEditor();
      }) };
      this.state = scheduled;
    });
  }

  private initEditor(): void {
    const isDark = isDarkTheme();
    const initialValue = this.value ?? this.getAttribute('data-initial-value') ?? '';

    const editor = monacoInstance.editor.create(this.container, {
      value: initialValue,
      language: 'yaml',
      theme: isDark ? 'vs-dark' : 'vs',
      automaticLayout: true,
      minimap: { enabled: false },
      lineNumbers: 'on',
      wordWrap: 'on',
      scrollBeyondLastLine: false,
      fontSize: 13,
      tabSize: 2,
      renderLineHighlight: 'line',
      folding: true,
      scrollbar: {
        verticalScrollbarSize: 10,
        horizontalScrollbarSize: 10,
      },
      padding: { top: 12, bottom: 12 },
      bracketPairColorization: { enabled: true },
      guides: { indentation: true },
    });

    const ready: EditorState = { kind: 'ready', editor, observer: new MutationObserver(() => {
      if (this.state === ready) editor.updateOptions({ theme: isDarkTheme() ? 'vs-dark' : 'vs' });
    }) };
    ready.observer.observe(document.body, { attributes: true, attributeFilter: ['data-theme'] });
    this.state = ready;

    // Expose globally for HTMX integration
    window.yamlEditor = this;
  }

  disconnectedCallback(): void {
    super.disconnectedCallback();
    const previous = this.state;
    this.state = { kind: 'disconnected' };
    if (window.yamlEditor === this) window.yamlEditor = null;
    switch (previous.kind) {
      case 'scheduled': cancelAnimationFrame(previous.frame); break;
      case 'ready': {
        this.value = previous.editor.getValue();
        previous.observer.disconnect();
        const model = previous.editor.getModel();
        previous.editor.dispose();
        model?.dispose();
        break;
      }
      case 'disconnected': case 'waiting': break;
      default: previous satisfies never;
    }
  }

  async importFile(file: File): Promise<void> {
    const session = this.state;
    if (session.kind !== 'ready') return;
    const pending = file.text();
    session.importing = pending;
    try {
      const text = await pending;
      if (this.state === session && session.importing === pending && window.yamlEditor === this) this.setValue(text);
    } finally {
      if (session.importing === pending) session.importing = undefined;
    }
  }

  protected render() {
    return html`<div class="yaml-editor-container" style="width: 100%; height: 100%;"></div>`;
  }
}

// Export/Import helpers
export function yamlEditorExport(filename = 'dashboard.yaml'): void {
  const yaml = window.yamlEditor?.getValue();
  if (!yaml) return;
  const blob = new Blob([yaml], { type: 'application/x-yaml' });
  const a = document.createElement('a');
  a.href = URL.createObjectURL(blob);
  a.download = filename;
  a.click();
  URL.revokeObjectURL(a.href);
}

export async function yamlEditorImport(file: File): Promise<void> {
  if (!file) return;
  await window.yamlEditor?.importFile(file);
}

// Expose on window for inline hyperscript usage
(window as any).yamlEditorExport = yamlEditorExport;
(window as any).yamlEditorImport = yamlEditorImport;
