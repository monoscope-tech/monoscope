import { LitElement, html } from 'lit';
import { customElement, state } from 'lit/decorators.js';
import { analysisFilters } from '../analytics';

type Kind = 'funnel' | 'retention' | 'paths';

// Writes a funnel, retention or paths query (Pkg.Parser.pAnalyzeSection) after the editor's current
// filters, so the text view always holds what the builder made and stays editable.
@customElement('analysis-builder')
export class AnalysisBuilder extends LitElement {
  protected createRenderRoot = () => this;
  @state() private kind: Kind = 'funnel';
  @state() private by = 'attributes.user.id';
  @state() private steps = ['', ''];
  @state() private within = '1d';
  @state() private strict = false;
  @state() private start = '';
  @state() private ret = '';
  @state() private period = '1w';
  @state() private count = 8;
  @state() private node = 'attributes.url.path';
  @state() private from = '';
  @state() private depth = 5;

  private apply() {
    const editor = document.getElementById('filterElement') as any;
    const by = this.by.trim() ? ` by ${this.by.trim()}` : '';
    const steps = this.steps.map((s) => s.trim()).filter(Boolean);
    const analysis = {
      funnel: `funnel${by} within ${this.within}${this.strict ? ' strict' : ''} steps (${steps.join(', ')})`,
      retention: `retention${by} start (${this.start.trim()}) return (${this.ret.trim()}) period ${this.period} count ${this.count}`,
      paths: `paths${by} node ${this.node.trim()}${this.from.trim() ? ` from (${this.from.trim()})` : ''} depth ${this.depth}`,
    }[this.kind];
    const filters = analysisFilters(editor?.getValue?.() ?? '');
    (window as any).queryEditorCall?.('handleAddQuery', [filters, analysis].filter(Boolean).join(' | '), true);
    (this.querySelector('[popover]') as HTMLElement | null)?.hidePopover();
  }

  private input(label: string, value: string, set: (v: string) => void, placeholder = '') {
    return html`<label class="flex flex-col gap-1 text-xs text-textWeak">${label}
      <input class="input input-sm w-full font-mono" .value=${value} placeholder=${placeholder} @input=${(e: Event) => set((e.target as HTMLInputElement).value)} /></label>`;
  }

  private select(label: string, value: string, options: string[], set: (v: string) => void) {
    return html`<label class="flex flex-col gap-1 text-xs text-textWeak">${label}
      <select class="select select-sm" @change=${(e: Event) => set((e.target as HTMLSelectElement).value)}>${options.map((o) => html`<option ?selected=${o === value}>${o}</option>`)}</select></label>`;
  }

  render() {
    const ready = { funnel: this.steps.filter((s) => s.trim()).length > 0, retention: !!(this.start.trim() && this.ret.trim()), paths: !!this.node.trim() }[this.kind];
    return html`
      <button type="button" class="btn btn-xs btn-ghost" popovertarget="analysis-builder-pop">Analyze</button>
      <div id="analysis-builder-pop" popover class="surface-raised w-96 space-y-3 rounded-xl border border-strokeWeak p-4 shadow-lg">
        <div role="tablist" class="tabs tabs-box tabs-xs">
          ${(['funnel', 'retention', 'paths'] as Kind[]).map((k) => html`<button type="button" role="tab" class="tab ${k === this.kind ? 'tab-active' : ''}" @click=${() => (this.kind = k)}>${{ funnel: 'Funnel', retention: 'Retention', paths: 'Flows' }[k]}</button>`)}
        </div>
        ${this.input('Count people by', this.by, (v) => (this.by = v), 'attributes.user.id')}
        ${this.kind === 'funnel'
          ? html`${this.steps.map((s, i) => html`<div class="flex items-end gap-1">${this.input(`Step ${i + 1}`, s, (v) => (this.steps = this.steps.map((x, j) => (j === i ? v : x))), 'attributes.url.path == "/signup"')}
                ${this.steps.length > 1 ? html`<button type="button" class="btn btn-xs btn-ghost" aria-label="Remove step ${i + 1}" @click=${() => (this.steps = this.steps.filter((_, j) => j !== i))}>✕</button>` : ''}</div>`)}
              <button type="button" class="btn btn-xs" @click=${() => (this.steps = [...this.steps, ''])}>Add step</button>
              <div class="flex items-end gap-3">${this.select('Within', this.within, ['1h', '1d', '7d', '30d'], (v) => (this.within = v))}
                <label class="flex items-center gap-2 text-xs"><input type="checkbox" class="checkbox checkbox-xs" .checked=${this.strict} @change=${(e: Event) => (this.strict = (e.target as HTMLInputElement).checked)} />Strict order</label></div>`
          : this.kind === 'retention'
            ? html`${this.input('Start event', this.start, (v) => (this.start = v), 'name == "POST /api/signup"')}
                ${this.input('Return event', this.ret, (v) => (this.ret = v), 'kind == "server"')}
                <div class="flex gap-3">${this.select('Period', this.period, ['1d', '1w'], (v) => (this.period = v))}
                  ${this.input('Periods', String(this.count), (v) => (this.count = Math.min(52, Math.max(1, Number(v) || 8))))}</div>`
            : html`${this.input('Node', this.node, (v) => (this.node = v))}
                ${this.input('Start from (optional)', this.from, (v) => (this.from = v), 'attributes.url.path == "/"')}
                ${this.input('Depth', String(this.depth), (v) => (this.depth = Math.min(20, Math.max(1, Number(v) || 5))))}`}
        <button type="button" class="btn btn-sm btn-primary w-full" ?disabled=${!ready} @click=${() => this.apply()}>Apply</button>
      </div>`;
  }
}
