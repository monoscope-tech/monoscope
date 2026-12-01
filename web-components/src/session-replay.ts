import { html, LitElement, nothing, PropertyValues, TemplateResult } from 'lit';
import { customElement, property, query, state } from 'lit/decorators.js';
import { EventType, eventWithTime } from '@rrweb/types';
import { ConsoleEvent } from './types/types';
import { Replayer } from '@rrweb/replay';
import { faSprite_ } from './assets';
const MS_10 = 10000;
const MS_30 = 30000;
// Speed presets, shared between keyboard shortcuts and the speed dropdown so
// ↑/↓ step through exactly the same values the user sees.
const SPEED_STEPS = [0.5, 1, 1.5, 2, 3, 4, 8, 16] as const;
type ReplayEvents = [eventWithTime, eventWithTime, ...eventWithTime[]];
type ReplaySource =
  | { kind: 'manifest'; base: string; segments: { key: string; firstTs: number }[]; loaded: number }
  | { kind: 'shared'; url: string };
type ReplayIdentity = { userEmail?: string | null; userName?: string | null; userId?: string | null };
type ReplaySession = { id: string; source: ReplaySource; controller: AbortController; identity: ReplayIdentity };
type Playback = { kind: 'playing' } | { kind: 'paused' } | { kind: 'ended'; resume: 'playing' | 'paused' };
type Download = { kind: 'streaming'; skipped: number } | { kind: 'complete' } | { kind: 'partial'; skipped: number };
type Preview = { kind: 'idle' } | { kind: 'visible'; player: Replayer } | { kind: 'retiring'; player: Replayer; timer: number };
type ReadyReplay = {
  kind: 'ready'; session: ReplaySession; player: Replayer; events: eventWithTime[];
  playback: Playback; download: Download; preview: Preview; frame: number | null;
  observer: MutationObserver; resizeObserver: ResizeObserver | null; resizeTimer: ReturnType<typeof setTimeout> | null;
  metaData: { startTime: number; endTime: number; totalTime: number };
};
type ReplayLoad = { kind: 'idle' } | { kind: 'loading'; session: ReplaySession }
  | { kind: 'failed'; session: ReplaySession; message: string } | ReadyReplay;

@customElement('session-replay')
export class SessionReplay extends LitElement {
  @property({ type: String }) private projectId: string = '';
  @property({ type: String }) private containerId: string = '';
  @property({ type: String }) private initialSession: string = '';
  // Share-page override: replay API lives at a share-scoped URL in that context.
  @property({ type: String }) private sessionUrl: string = '';
  @property({ type: String }) private hideControls: string = '';
  @property({ type: String }) private consoleOpen: string = '';
  @property({ type: String }) private fullWidth: string = '';

  @state() private activityWidth = 0;
  @query('#replayerOuterContainer') private replayerOuterContainer!: HTMLElement;
  @query('#progressBar') private progressBar!: HTMLElement;
  @state() private playSpeed = 1;
  @state() private skipInactive = true;
  @state() private consoleEventsEnable = [true, true, true]; // error, warn, info;
  @state() private loadState: ReplayLoad = { kind: 'idle' };

  @state() private consoleEvents: ConsoleEvent[] = [];
  @state() private currentEventTime: number = 0;
  @state() private currentTime = 0;
  @state() private syncScrolling = true;
  @state() private trickTarget = 0;
  @state() private sessionIdCopied = false;
  @state() private consoleCopy: { timestamp: number; field: 'message' | 'trace'; status: 'copied' | 'failed' } | null = null;
  @state() private momentLinkCopied = false;
  @state() private showShortcuts = false;
  // Timeline markers: errors/warnings rendered as ticks on the scrubber,
  // page navigations rendered as dashes below. Times are offsets from start.
  @state() private errorTicks: number[] = [];
  @state() private warnTicks: number[] = [];
  @state() private navMarkers: { offset: number; href: string }[] = [];

  private startX: number | null = null;
  private sessionStart = 0;
  private seenFirstMeta = false;
  private containerWidth = 1024;

  private containerHeight = 550;
  private iframeWidth = 1117;
  private iframeHeight = 927;
  private abortController: AbortController | null = null;
  private consoleTypesCounts = { error: 0, warn: 0, info: 0 };
  private get player() { return this.loadState.kind === 'ready' ? this.loadState.player : null; }
  private get metaData() { return this.loadState.kind === 'ready' ? this.loadState.metaData : { startTime: 0, endTime: 0, totalTime: 0 }; }
  private get isLoading() { return this.loadState.kind === 'loading'; }
  private get loadError() { return this.loadState.kind === 'failed' ? this.loadState.message : null; }
  private get currentSessionId() { return this.loadState.kind === 'idle' ? '' : this.loadState.session.id; }
  private get userEmail() { return this.loadState.kind === 'idle' ? null : this.loadState.session.identity.userEmail ?? null; }
  private get userName() { return this.loadState.kind === 'idle' ? null : this.loadState.session.identity.userName ?? null; }
  private get userIdLabel() { return this.loadState.kind === 'idle' ? null : this.loadState.session.identity.userId ?? null; }
  private get partialLoad() {
    if (this.loadState.kind !== 'ready') return false;
    const download = this.loadState.download;
    return download.kind !== 'complete' && download.skipped > 0;
  }
  private get paused() {
    if (this.loadState.kind !== 'ready') return false;
    const playback = this.loadState.playback;
    return playback.kind === 'paused' || (playback.kind === 'ended' && playback.resume === 'paused');
  }
  private get finished() { return this.loadState.kind === 'ready' && this.loadState.playback.kind === 'ended'; }
  private owns(session: ReplaySession) {
    return (this.loadState.kind === 'loading' || this.loadState.kind === 'ready') && this.loadState.session === session;
  }
  constructor() {
    super();
    // Hydrate console-panel width from prior session so users don't have to re-size it
    const savedWidth = Number(localStorage.getItem('replay-activity-width') ?? '');
    this.activityWidth = Number.isFinite(savedWidth) && savedWidth >= 0 ? Math.min(savedWidth, 600) : 0;

    this.updateScale = this.updateScale.bind(this);
    this.handleConsoleEvents = this.handleConsoleEvents.bind(this);
    this.loopTimer = this.loopTimer.bind(this);
    this.stopTimer = this.stopTimer.bind(this);
    this.play = this.play.bind(this);
    this.pause = this.pause.bind(this);
    this.goTo = this.goTo.bind(this);
    this.fetchNewSessionData = this.fetchNewSessionData.bind(this);
    this.closePlayerWindow = this.closePlayerWindow.bind(this);
  }

  connectedCallback() {
    super.connectedCallback();
    this.abortController?.abort();
    this.abortController = new AbortController();
    const { signal } = this.abortController;

    document.addEventListener('mouseup', () => {
      document.body.style.userSelect = '';
      if (this.startX !== null) {
        // Persist the panel width, not the cursor position — previous behavior stored
        // e.clientX which was meaningless to replay on next mount.
        localStorage.setItem('replay-activity-width', String(Math.max(0, Math.round(this.activityWidth))));
      }
      this.startX = null;
    }, { signal });

    document.addEventListener('mousemove', (e) => {
      if (this.startX !== null) {
        const diff = this.startX - e.clientX;
        // Clamp between fully closed and 600px — prevents panels that eat the player
        // or drag off into negative territory when the user overshoots.
        this.activityWidth = Math.min(600, Math.max(0, this.activityWidth + diff));
        this.startX = e.clientX;
      }
    }, { signal });

    document.addEventListener('keydown', this.handleKeydown, { signal });

    window.addEventListener('loadSessionReplay', (e) => {
      const { sessionId } = (e as CustomEvent<{ sessionId: string }>).detail;
      document.getElementById(this.containerId)?.classList.remove('hidden');
      this.fetchNewSessionData(sessionId);
      updateUrlState('session_replay', sessionId);
    }, { signal });
  }

  // Keyboard shortcuts — only fire when the player window is visible and the
  // user isn't typing in an input. Mirrors conventions from YouTube/video.js.
  private handleKeydown = (e: KeyboardEvent) => {
    if (e.defaultPrevented) return;
    const container = document.querySelector(`#${this.containerId}`);
    if (!container || container.classList.contains('hidden')) return;

    // Escape closes the shortcuts panel first (if open), otherwise the player.
    if (e.key === 'Escape') {
      if (this.showShortcuts) this.showShortcuts = false;
      else this.closePlayerWindow();
      e.preventDefault();
      return;
    }
    // ? toggles the keyboard shortcuts panel — works even while loading so users
    // can discover the hotkeys without needing a session to be ready.
    if (e.key === '?') {
      this.showShortcuts = !this.showShortcuts;
      e.preventDefault();
      return;
    }
    if (this.isLoading || this.loadError) return;

    const t = e.target as HTMLElement | null;
    if (t?.closest('button, summary, input, textarea, select, a[href], [role="button"], [role="slider"]') || t?.isContentEditable) return;

    // Don't hijack Cmd/Ctrl/Alt combos — those belong to the browser/OS
    if (e.metaKey || e.ctrlKey || e.altKey) return;

    const total = this.metaData.totalTime || 0;
    switch (e.key) {
      case ' ':
      case 'k':
        this.paused ? this.play() : this.pause();
        e.preventDefault();
        break;
      case 'ArrowLeft':
      case 'j':
        this.goTo(Math.max(0, this.currentTime - MS_10));
        e.preventDefault();
        break;
      case 'ArrowRight':
      case 'l':
        this.goTo(Math.min(total, this.currentTime + MS_10));
        e.preventDefault();
        break;
      // Vertical arrows = larger time jumps than ←/→. ↑ rewinds (earlier,
      // matches "scroll up = older content"), ↓ advances. Gives users two
      // seek magnitudes (10s fine, 30s coarse) without leaving the home row.
      case 'ArrowUp':
        this.goTo(Math.max(0, this.currentTime - MS_30));
        e.preventDefault();
        break;
      case 'ArrowDown':
        this.goTo(Math.min(total, this.currentTime + MS_30));
        e.preventDefault();
        break;
      // < / > match YouTube's speed shortcuts — the dropdown remains the
      // primary speed UI, these are for keyboard-forward power users.
      case '<':
      case ',': {
        const i = (SPEED_STEPS as readonly number[]).indexOf(this.playSpeed);
        this.playSpeed = SPEED_STEPS[Math.max(i - 1, 0)] ?? this.playSpeed;
        e.preventDefault();
        break;
      }
      case '>':
      case '.': {
        const i = (SPEED_STEPS as readonly number[]).indexOf(this.playSpeed);
        this.playSpeed = SPEED_STEPS[Math.min(i + 1, SPEED_STEPS.length - 1)] ?? this.playSpeed;
        e.preventDefault();
        break;
      }
      case 'Home':
        this.goTo(0);
        e.preventDefault();
        break;
      case 'End':
        this.goTo(total);
        e.preventDefault();
        break;
      case 'n':
        this.jumpToNextError();
        e.preventDefault();
        break;
      case 'N':
        this.jumpToPrevError();
        e.preventDefault();
        break;
      default:
        if (e.key >= '0' && e.key <= '9') {
          // 0–9 jump to 0%, 10%, …, 90% — matches YouTube
          this.goTo(total * (Number(e.key) / 10));
          e.preventDefault();
        }
    }
  };

  disconnectedCallback() {
    super.disconnectedCallback();
    try {
      this.releaseSession();
    } finally {
      this.abortController?.abort();
      this.abortController = null;
      document.removeEventListener('keydown', this.handleKeydown);
    }
  }

  private destroyPlayer(player: Replayer) {
    // A morph can remove rrweb's wrapper before cleanup.
    try { player.destroy(); } catch (e) { if (!(e instanceof DOMException && e.name === 'NotFoundError')) throw e; }
  }

  private releaseSession() {
    const previous = this.loadState;
    this.loadState = { kind: 'idle' };
    if (previous.kind !== 'idle') previous.session.controller.abort();
    this.currentTime = 0;
    this.consoleEvents = [];
    this.errorTicks = [];
    this.warnTicks = [];
    this.navMarkers = [];
    this.consoleTypesCounts = { error: 0, warn: 0, info: 0 };
    if (previous.kind !== 'ready') return;
    previous.observer.disconnect();
    previous.resizeObserver?.disconnect();
    if (previous.resizeTimer !== null) clearTimeout(previous.resizeTimer);
    if (previous.frame !== null) cancelAnimationFrame(previous.frame);
    const preview = previous.preview;
    if (preview.kind === 'retiring') clearTimeout(preview.timer);
    try { this.destroyPlayer(previous.player); }
    finally { if (preview.kind !== 'idle') this.destroyPlayer(preview.player); }
  }

  handleConsoleEvents(event: eventWithTime) {
    if (event.type === EventType.Plugin && event.data.plugin === 'rrweb/console@1') {
      this.currentEventTime = event.timestamp;
    }
  }

  play(tm?: number) {
    if (this.loadState.kind !== 'ready') return;
    const ready = this.loadState;
    const to = tm !== undefined ? tm : this.currentTime;
    const seek = Math.max(0, Math.min(to, this.metaData.totalTime));
    ready.playback = seek >= this.metaData.totalTime ? { kind: 'ended', resume: 'playing' } : { kind: 'playing' };
    ready.player.play(seek);
    this.requestUpdate();
    this.loopTimer();
  }

  pause() {
    if (this.loadState.kind !== 'ready') return;
    const ready = this.loadState;
    this.currentTime = Math.min(ready.metaData.totalTime, ready.player.getCurrentTime());
    ready.playback = this.currentTime >= ready.metaData.totalTime ? { kind: 'ended', resume: 'paused' } : { kind: 'paused' };
    ready.player.pause();
    this.stopTimer();
    this.requestUpdate();
  }

  goTo(tm: number, paused = false) {
    if (this.loadState.kind !== 'ready') return;
    const ready = this.loadState;
    ready.player.pause();
    this.stopTimer();
    this.currentTime = Math.max(0, Math.min(tm, this.metaData.totalTime));
    ready.playback = this.currentTime >= this.metaData.totalTime ? { kind: 'ended', resume: paused ? 'paused' : 'playing' } : { kind: paused ? 'paused' : 'playing' };
    if (paused) ready.player.pause(this.currentTime);
    else this.play(this.currentTime);
    this.requestUpdate();
  }

  loopTimer() {
    this.stopTimer();
    if (this.loadState.kind !== 'ready' || this.loadState.playback.kind !== 'playing') return;
    const ready = this.loadState;
    const update = () => {
      if (this.loadState !== ready || ready.playback.kind !== 'playing') return;
      this.currentTime = Math.min(ready.metaData.totalTime, ready.player.getCurrentTime());

      if (this.currentTime < this.metaData.totalTime) {
        ready.frame = requestAnimationFrame(update);
      } else {
        ready.playback = { kind: 'ended', resume: 'playing' };
        ready.frame = null;
        this.requestUpdate();
      }
    };

    ready.frame = requestAnimationFrame(update);
  }

  stopTimer() {
    if (this.loadState.kind === 'ready' && this.loadState.frame !== null) {
      cancelAnimationFrame(this.loadState.frame);
      this.loadState.frame = null;
    }
  }

  debounce(fn: () => void) {
    if (this.loadState.kind !== 'ready') return;
    const ready = this.loadState;
    if (ready.resizeTimer !== null) clearTimeout(ready.resizeTimer);
    ready.resizeTimer = setTimeout(() => {
      ready.resizeTimer = null;
      if (this.loadState === ready) fn();
    }, 10);
  }

  updateContainerWidths() {
    const frameContainer = this.querySelector('.player-frame') as HTMLElement;
    frameContainer.style.width = `${this.containerWidth}px`;
    frameContainer.style.height = `${this.containerHeight}px`;
  }
  // Inline embeds (fullWidth) own their height, so fit it to the recording's aspect
  // instead of a fixed 550px that letterboxes wide recordings and crops tall ones.
  private fitHeight() {
    if (!this.fullWidth) return;
    const maxH = Math.max(160, window.innerHeight - 132 - 96); // 132 player chrome, ~96 workspace header
    const h = Math.max(160, Math.min(maxH, Math.round((this.containerWidth * this.iframeHeight) / this.iframeWidth)));
    if (h !== this.containerHeight) {
      this.containerHeight = h;
      this.requestUpdate();
    }
  }
  updateScale = () => {
    this.fitHeight();
    this.updateContainerWidths();
    const el = this.player?.wrapper;
    const widthScale = this.containerWidth / this.iframeWidth;
    const heightScale = this.containerHeight / this.iframeHeight;
    if (el) {
      el.style.transform = `scale(${Math.min(widthScale, heightScale)}) translate(-50%, -50%)`;
    }
  };

  protected updated(changedProperties: PropertyValues): void {
    // Focus the cheatsheet's close button each time the panel opens so
    // keyboard and screen-reader users land inside the dialog without
    // having to mouse in first. Runs outside the player guard because the
    // panel can be opened before any session has loaded.
    if (changedProperties.has('showShortcuts') && this.showShortcuts) {
      requestAnimationFrame(() => {
        this.renderRoot.querySelector<HTMLElement>('[aria-label="Close shortcuts panel"]')?.focus();
      });
    }
    if (this.player) {
      if (changedProperties.has('activityWidth')) {
        this.debounce(() => {
          const mContainer = Number(getComputedStyle(this.replayerOuterContainer).width.replace('px', ''));
          this.containerWidth = mContainer - this.activityWidth;
          this.updateScale();
        });
      }
      if (changedProperties.has('skipInactive')) {
        this.player?.setConfig({ skipInactive: this.skipInactive });
      }
      if (changedProperties.has('playSpeed')) {
        const playing = this.loadState.kind === 'ready' && this.loadState.playback.kind === 'playing';
        if (playing) this.currentTime = this.player.getCurrentTime();
        this.player.pause();
        this.player?.setConfig({ speed: this.playSpeed });
        if (playing) this.play();
      }
      if (changedProperties.has('currentEventTime')) {
        if (this.syncScrolling) {
          requestAnimationFrame(() => {
            const list = this.renderRoot.querySelector<HTMLElement>('#replay-console-events');
            const element = list?.querySelector<HTMLElement>('#a-' + this.currentEventTime);
            if (list && element) {
              list.scrollTo({
                top: list.scrollTop + element.getBoundingClientRect().top - list.getBoundingClientRect().top - (list.clientHeight - element.clientHeight) / 2,
                behavior: 'smooth',
              });
            }
          });
        }
      }
    }
  }

  static formatTime(timestamp: number): string {
    const totalSeconds = Math.floor(timestamp / 1000);
    const hours = Math.floor(totalSeconds / 3600);
    const minutes = Math.floor((totalSeconds % 3600) / 60);
    const seconds = totalSeconds % 60;

    const pad = (num: number) => String(num).padStart(2, '0');

    if (hours > 0) {
      return `${pad(hours)}:${pad(minutes)}:${pad(seconds)}`;
    } else {
      return `${pad(minutes)}:${pad(seconds)}`;
    }
  }

  toggleConsoleEvent(indx: number) {
    this.consoleEventsEnable[indx] = !this.consoleEventsEnable[indx];
    this.consoleEventsEnable = [...this.consoleEventsEnable];
  }

  private initiatePlayer(events: ReplayEvents, session: ReplaySession): ReadyReplay {
    const target = this.querySelector('#playerWrapper') as HTMLElement;
    this.currentTime = 0;
    this.consoleEvents = [];
    this.consoleTypesCounts = { error: 0, warn: 0, info: 0 };
    this.errorTicks = [];
    this.warnTicks = [];
    this.navMarkers = [];
    this.seenFirstMeta = false;
    const player = new Replayer(events, { root: target, plugins: [{ handler: event => { if (this.owns(session)) this.handleConsoleEvents(event as eventWithTime); } }], skipInactive: this.skipInactive, speed: this.playSpeed });
    const ready: ReadyReplay = {
      kind: 'ready', session, player, events: [...events], metaData: player.getMetaData(),
      playback: { kind: 'playing' }, download: session.source.kind === 'manifest' ? { kind: 'streaming', skipped: 0 } : { kind: 'complete' },
      preview: { kind: 'idle' }, frame: null, resizeObserver: null, resizeTimer: null,
      observer: new MutationObserver(mutations => {
        if (this.loadState !== ready) return;
        for (const mutation of mutations) {
          if (mutation.type === 'attributes' && (mutation.attributeName === 'width' || mutation.attributeName === 'height')) {
            this.iframeWidth = Number(player.iframe.getAttribute('width'));
            this.iframeHeight = Number(player.iframe.getAttribute('height'));
            this.updateScale();
          }
        }
      }),
    };
    this.loadState = ready;
    this.sessionStart = this.metaData.startTime;
    this.ingestMarkers(events);
    this.updateScale();
    // Honor ?t=SECONDS from the URL exactly once per fresh load — so a shared
    // link lands on the right moment. Clamp to session bounds in case events
    // changed since the link was copied.
    const params = new URLSearchParams(window.location.search);
    const tRaw = params.get('t');
    const startMs = tRaw ? Math.max(0, Math.min(this.metaData.totalTime, Number(tRaw) * 1000)) : 0;
    this.play(startMs);
    ready.observer.observe(player.iframe, { attributes: true, attributeFilter: ['width', 'height'] });

    // Create ResizeObserver only when player is active
    const container = this.renderRoot.querySelector<HTMLDivElement>('#replayerOuterContainer');
    if (container) {
      ready.resizeObserver = new ResizeObserver((entries) => {
        if (this.loadState !== ready) return;
        this.debounce(() => {
          for (let entry of entries) {
            const { width, height } = entry.contentRect;
            const comp = getComputedStyle(this.replayerOuterContainer);
            const mContainer = Number(comp.width.replace('px', ''));
            const mHeight = Number(comp.height.replace('px', ''));
            this.containerWidth = mContainer - this.activityWidth;
            this.containerHeight = mHeight - 132;

            this.updateScale();
          }
        });
      });
      ready.resizeObserver.observe(container);
    }
    return ready;
  }

  // Append timeline markers for a batch of events (relative to sessionStart).
  // Append-only so it's reused verbatim for the initial shard and every shard
  // streamed in afterwards; new array identities let Lit re-render the scrubber.
  private ingestMarkers(unsorted: eventWithTime[]) {
    const events = [...unsorted].sort((a, b) => a.timestamp - b.timestamp);
    const errs: number[] = [];
    const warns: number[] = [];
    const navs: { offset: number; href: string }[] = [];
    events.forEach((event) => {
      if (event.type === EventType.Plugin && event.data.plugin === 'rrweb/console@1') {
        const ev = event as ConsoleEvent;
        const level = ev.data.payload.level;
        this.consoleTypesCounts[level] += 1;
        this.consoleEvents.push(ev);
        const offset = event.timestamp - this.sessionStart;
        if (level === 'error') errs.push(offset);
        else if (level === 'warn') warns.push(offset);
      } else if (event.type === EventType.Meta) {
        if (this.seenFirstMeta) navs.push({ offset: event.timestamp - this.sessionStart, href: event.data.href ?? '' });
        this.seenFirstMeta = true;
      }
    });
    // Mutate the marker arrays in place — appending per shard with a fresh copy
    // each time is O(shards²) over a long multi-shard stream. requestUpdate() keeps
    // Lit re-rendering the scrubber ticks + console list without the copy.
    this.errorTicks.push(...errs);
    this.warnTicks.push(...warns);
    this.navMarkers.push(...navs);
    this.requestUpdate();
  }

  // Feed a streamed shard's events into the live player and extend derived state.
  private async appendEvents(events: eventWithTime[]) {
    if (this.loadState.kind !== 'ready' || events.length === 0) return;
    const ready = this.loadState;
    const player = ready.player;
    for (const ev of events) {
      try {
        player.addEvent(ev);
      } catch (e) {
        console.warn('addEvent failed for streamed replay event:', e);
      }
      ready.events.push(ev); // grow in place; concat per shard is O(shards²)
    }
    // rrweb queues addEvent in a microtask; reading metadata sooner misses the shard's tail.
    await Promise.resolve();
    if (this.loadState !== ready) return;
    this.ingestMarkers(events);
    ready.metaData = player.getMetaData();
    // Playback can hit the end of the *loaded-so-far* shards while later ones are
    // still streaming — that's not the real end of the session. Clear the finished
    // state and resume (respecting an explicit user pause) so multi-shard sessions
    // don't halt at a shard boundary showing the "End of session" card.
    if (this.finished && this.currentTime < this.metaData.totalTime) {
      if (this.paused) ready.playback = { kind: 'paused' };
      else this.play(this.currentTime);
      this.requestUpdate();
    }
  }

  private async fetchReplayJson(session: ReplaySession, url: string, segment = false) {
    const resp = await fetch(url, { method: 'GET', headers: { Accept: 'application/json' }, signal: session.controller.signal });
    if (!resp.ok) throw new Error(segment ? `Couldn’t load recording segment (HTTP ${resp.status}).` : `Couldn’t reach the replay service (HTTP ${resp.status}).`);
    return resp.json();
  }

  private async fetchSegment(session: ReplaySession, source: Extract<ReplaySource, { kind: 'manifest' }>): Promise<eventWithTime[]> {
    const data = await this.fetchReplayJson(session, `${source.base}/shard?key=${encodeURIComponent(source.segments[source.loaded].key)}`, true);
    return Array.isArray(data) ? (data as eventWithTime[]) : [];
  }

  // Stream shards one at a time after playback has started, feeding each into the
  // live timeline. A transient failure on one shard retries with backoff, then
  // skips that shard and continues (flagging a partial load) rather than
  // truncating the entire tail of the recording. Bails if the user switched away.
  private async prefetchRemaining(ready: ReadyReplay) {
    const { session, download } = ready;
    const source = session.source;
    if (source.kind !== 'manifest' || download.kind !== 'streaming') return;
    const maxRetries = 2;
    while (source.loaded < source.segments.length) {
      let attempt = 0;
      for (;;) {
        if (!this.owns(session)) return;
        try {
          const evs = await this.fetchSegment(session, source);
          if (!this.owns(session)) return;
          await this.appendEvents(evs);
          if (!this.owns(session)) return;
          break;
        } catch (e) {
          if (!this.owns(session)) return;
          if (attempt < maxRetries) {
            attempt += 1;
            await new Promise<void>(resolve => {
              const done = () => { clearTimeout(timer); session.controller.signal.removeEventListener('abort', done); resolve(); };
              const timer = setTimeout(done, 300 * attempt);
              session.controller.signal.addEventListener('abort', done, { once: true });
            });
            continue;
          }
          // Give up on this one shard but keep loading the rest; surface that
          // the recording is incomplete instead of silently dropping the tail.
          console.warn(`Replay shard ${source.loaded} failed after retries; skipping:`, e);
          download.skipped++;
          this.requestUpdate();
          break;
        }
      }
      source.loaded += 1;
    }
    ready.download = download.skipped ? { kind: 'partial', skipped: download.skipped } : { kind: 'complete' };
    this.requestUpdate();
  }

  // Both transports validate and start playback through the same boundary.
  private startPlaybackWith(events: unknown, session: ReplaySession): ReadyReplay | null {
    if (!Array.isArray(events)) {
      this.failSession(session, 'The replay service returned an unexpected response. Retry, or contact support with the session ID below.');
      return null;
    }
    if (events.length < 2) {
      this.failSession(session, 'This recording has too few events to play back — the session likely ended before recording started (closed tab, network drop, or SDK misconfiguration).');
      return null;
    }
    return this.initiatePlayer(events as ReplayEvents, session);
  }

  private failSession(session: ReplaySession, message: string) {
    if (!this.owns(session)) return;
    this.releaseSession();
    this.loadState = { kind: 'failed', session, message };
  }

  private async loadSession(session: ReplaySession) {
    const source = session.source;
    try {
      let events: unknown;
      if (source.kind === 'shared') {
        const data = await this.fetchReplayJson(session, source.url);
        if (!this.owns(session)) return;
        session.identity = { userEmail: data.userEmail, userName: data.userName, userId: data.userId };
        if (data.error) return this.failSession(session, data.error);
        events = data.events;
      } else {
        const manifest = await this.fetchReplayJson(session, `${source.base}/manifest`);
        if (!this.owns(session)) return;
        session.identity = manifest.meta ?? {};
        this.requestUpdate();
        if (manifest.errorMsg) return this.failSession(session, manifest.errorMsg);
        source.segments = Array.isArray(manifest.segments) ? manifest.segments : [];
        if (!source.segments.length) return this.failSession(session, 'No recorded events found for this session.');
        let initial: eventWithTime[] = [];
        while (source.loaded < source.segments.length && initial.length < 2) {
          const evs = await this.fetchSegment(session, source);
          if (!this.owns(session)) return;
          source.loaded++;
          initial = initial.concat(evs);
        }
        events = initial;
      }
      const ready = this.startPlaybackWith(events, session);
      if (ready) void this.prefetchRemaining(ready);
    } catch (error) {
      if (!this.owns(session)) return;
      console.error(source.kind === 'manifest' ? 'Failed to load session replay manifest:' : 'Failed to load session replay:', error);
      this.failSession(session, (error instanceof Error && error.message) || 'We couldn’t load this session. Check your connection and retry.');
    }
  }

  fetchNewSessionData(sessionId: string) {
    try {
      this.releaseSession();
    } catch (error) {
      console.warn('Replayer destroy failed:', error);
    }
    const session: ReplaySession = {
      id: sessionId, controller: new AbortController(), identity: {},
      source: this.sessionUrl ? { kind: 'shared', url: this.sessionUrl }
        : { kind: 'manifest', base: `/p/${this.projectId}/replay_session/${sessionId}`, segments: [], loaded: 0 },
    };
    this.loadState = { kind: 'loading', session };
    void this.loadSession(session);
  }

  // Human label for the session's user, falling back through the identity fields
  // we persist on the session row. Returns null if we know nothing about them.
  private userLabel(): string | null {
    return this.userEmail ?? this.userName ?? this.userIdLabel ?? null;
  }

  // ISO-ish starting timestamp for the header. rrweb's metaData.startTime is only
  // known after the player initializes, so before that we render "—".
  private formattedStartedAt(): string {
    if (!this.metaData.startTime) return '—';
    const d = new Date(this.metaData.startTime);
    return d.toLocaleString(undefined, { dateStyle: 'medium', timeStyle: 'short' });
  }

  private copySessionId = async () => {
    if (!this.currentSessionId) return;
    try {
      await navigator.clipboard.writeText(this.currentSessionId);
      this.sessionIdCopied = true;
      setTimeout(() => (this.sessionIdCopied = false), 1500);
    } catch (err) {
      // Clipboard blocked (insecure context, iframe without permission, Safari private).
      // The "Copied!" state stays false, giving implicit visual feedback; log so devs notice.
      console.warn('clipboard.writeText failed for session id:', err);
    }
  };

  // Copy a shareable URL pointing at the current moment. Support will paste
  // this in a ticket and the link-opener lands on exactly this timestamp —
  // the delight of a bug report that replays itself.
  private shareAtTimestamp = async () => {
    if (!this.currentSessionId) return;
    const url = new URL(window.location.href);
    url.searchParams.set('session_replay', this.currentSessionId);
    url.searchParams.set('t', String(Math.max(0, Math.floor(this.currentTime / 1000))));
    try {
      await navigator.clipboard.writeText(url.toString());
      this.momentLinkCopied = true;
      setTimeout(() => (this.momentLinkCopied = false), 1500);
    } catch (err) {
      console.warn('clipboard.writeText failed for share link:', err);
    }
  };

  private retryLoad = () => {
    if (this.currentSessionId) this.fetchNewSessionData(this.currentSessionId);
  };

  // Seek to the next / previous error tick past (or before) the current time.
  // A 250ms slop stops "next" from landing on the tick we're already sitting on.
  private jumpToNextError = () => {
    const next = this.errorTicks.find((t) => t > this.currentTime + 250);
    if (next !== undefined) this.goTo(next);
  };
  private jumpToPrevError = () => {
    const prev = [...this.errorTicks].reverse().find((t) => t < this.currentTime - 250);
    if (prev !== undefined) this.goTo(prev);
  };

  protected firstUpdated(_changedProperties: PropertyValues): void {
    this.makeDraggable();
    // fullWidth: stretch to host element's available width (issue page) instead of the inner container's
    // default min-w. Without this the player stays at min-w-[640px] regardless of available space.
    const hostWidth = this.fullWidth ? this.getBoundingClientRect().width : 0;
    // Preserve the recording on narrow hosts, including when desktop saved a wide console.
    if (hostWidth > 0 && hostWidth < 640) this.activityWidth = 0;
    else if (this.consoleOpen && localStorage.getItem('replay-activity-width') === null && this.activityWidth === 0) {
      this.activityWidth = 300;
    }
    const mContainer = hostWidth > 0 ? hostWidth : Number(getComputedStyle(this.replayerOuterContainer).width.replace('px', ''));
    this.containerWidth = mContainer - this.activityWidth;
    this.fitHeight();
    // initialSession (share/anomaly pages) renders inline; a ?session_replay= deep
    // link on the log explorer targets the floating wrapper, which starts hidden —
    // reveal it before loading so shared "Share moment" links actually play.
    const urlSession = new URLSearchParams(window.location.search).get('session_replay');
    if (this.initialSession) {
      this.fetchNewSessionData(this.initialSession);
    } else if (urlSession) {
      document.getElementById(this.containerId)?.classList.remove('hidden');
      this.fetchNewSessionData(urlSession);
    }
  }

  handleTrickPlay(e: MouseEvent) {
    if (this.loadState.kind !== 'ready') return;
    const ready = this.loadState;
    const preview = ready.preview;
    if (preview.kind === 'retiring') clearTimeout(preview.timer);
    const player = preview.kind === 'idle' ? new Replayer(ready.events, { root: this.querySelector('#trickPlayerContainer')! }) : preview.player;
    ready.preview = { kind: 'visible', player };
    const x = e.clientX;
    const bounding = this.progressBar.getBoundingClientRect();
    const toWidth = x - bounding.x;
    const toGo = (toWidth * this.metaData.totalTime) / bounding.width;
    const el = player.wrapper;
    const iframe = player.iframe;
    const widthSc = 240 / Number(iframe.getAttribute('width'));
    const heightSc = 160 / Number(iframe.getAttribute('height'));
    if (el) {
      el.style.transform = `scale(${Math.min(widthSc, heightSc)}) translate(-50%, -50%)`;
    }
    player.play(toGo);
    this.trickTarget = toGo;
  }

  private retirePreview() {
    if (this.loadState.kind !== 'ready') return;
    const ready = this.loadState;
    const preview = ready.preview;
    if (preview.kind === 'idle') return;
    if (preview.kind === 'retiring') clearTimeout(preview.timer);
    preview.player.pause();
    const retiring = { kind: 'retiring', player: preview.player, timer: window.setTimeout(() => {
      if (this.loadState !== ready || ready.preview !== retiring) return;
      this.destroyPlayer(retiring.player);
      ready.preview = { kind: 'idle' };
    }, 1000) } satisfies Preview;
    ready.preview = retiring;
  }

  closePlayerWindow() {
    document.getElementById(this.containerId)?.classList.add('hidden');
    this.releaseSession();
  }

  private copyConsoleText = async (event: ConsoleEvent, field: 'message' | 'trace') => {
    const text = (field === 'message' ? event.data.payload.payload : event.data.payload.trace).join('\n');
    try {
      await navigator.clipboard.writeText(text);
      this.consoleCopy = { timestamp: event.timestamp, field, status: 'copied' };
    } catch {
      this.consoleCopy = { timestamp: event.timestamp, field, status: 'failed' };
    }
    const result = this.consoleCopy;
    setTimeout(() => { if (this.consoleCopy === result) this.consoleCopy = null; }, 2000);
  };

  private consoleCopyLabel(timestamp: number, field: 'message' | 'trace'): string {
    return this.consoleCopy?.timestamp === timestamp && this.consoleCopy.field === field
      ? this.consoleCopy.status === 'copied' ? 'Copied' : 'Copy failed'
      : 'Copy';
  }

  displayConsoleEvent = (event: ConsoleEvent) => {
    const payload = event.data.payload;
    let textColor = '';
    let hoverColor = '';

    switch (payload.level) {
      case 'error':
        textColor = 'text-textError';
        hoverColor = 'hover:bg-fillError-weak';
        break;
      case 'warn':
        textColor = 'text-textWarning';
        hoverColor = 'hover:bg-fillWarning-weak';
        break;
      case 'info':
        textColor = 'text-textBrand';
        hoverColor = 'hover:bg-fillBrand-weak';
        break;
      default:
        return nothing;
    }

    return html`
      <details class="group/console min-w-0 border-b border-strokeWeak open:bg-fillWeaker" id="a-${event.timestamp}">
        <summary class="flex items-center gap-2 px-3 py-2 cursor-pointer list-none [&::-webkit-details-marker]:hidden ${hoverColor} ${this.currentEventTime === event.timestamp ? 'bg-fillBrand-weak' : ''} focus-visible:outline-2 focus-visible:outline-offset-[-2px]">
          <span class="h-1.5 w-1.5 shrink-0 rounded-full bg-current ${textColor}"></span>
          <span class="text-2xs tabular-nums text-textWeak shrink-0">${SessionReplay.formatTime(event.timestamp - this.metaData.startTime)}</span>
          <span class="flex-1 min-w-0 truncate text-xs ${textColor}" title=${payload.payload.join('')}>${payload.payload.join('').substring(0, 100)}</span>
          <span class="shrink-0 text-textWeak" aria-hidden="true">${faSprite_('chevron-right', 'regular', 'w-3 h-3 group-open/console:rotate-90')}</span>
        </summary>
        <div class="px-3 pb-3 space-y-3 min-w-0">
          ${(
            [
              ['message', 'Message', 'console message', textColor, payload.payload],
              ['trace', 'Stack trace', 'stack trace', 'text-textStrong', payload.trace],
            ] as const
          )
            .filter(([field, , , , lines]) => field === 'message' || lines.length > 0)
            .map(
              ([field, label, copyLabel, color, lines]) => html`<div class="rounded-lg bg-bgBase p-3 min-w-0">
                <div class="flex items-center justify-between gap-2 mb-2">
                  <span class="text-2xs font-semibold text-textWeak">${label}</span>
                  <button type="button" class="btn btn-xs btn-ghost h-6 min-h-6 px-1 text-textWeak" aria-label="Copy ${copyLabel}" title="Copy ${copyLabel}" @click=${() => this.copyConsoleText(event, field)}>
                    ${faSprite_('copy', 'regular', 'h-3 w-3')}<span role="status" aria-live="polite">${this.consoleCopyLabel(event.timestamp, field)}</span>
                  </button>
                </div>
                <pre class="m-0 text-xs leading-relaxed font-mono whitespace-pre-wrap break-normal [overflow-wrap:anywhere] ${color}">${lines.join('\n')}</pre>
              </div>`
            )}
        </div>
      </details>
    `;
  };

  render() {
    // The header spans the replay column only, so the console panel's width never buys it
    // room. Below ~760px demote every control to icon-only (tooltips and aria-labels carry
    // the words) so the identity keeps its width; icon buttons keep a 44px-wide target.
    const enabledLevels = { error: this.consoleEventsEnable[0], warn: this.consoleEventsEnable[1], info: this.consoleEventsEnable[2] };
    const visibleConsoleEvents = this.consoleEvents.filter((event) => enabledLevels[event.data.payload.level]);
    const compactHeader = this.containerWidth < 760;
    const compactBtn = compactHeader ? 'min-w-9 justify-center' : '';
    return html`<div
      class="flex overflow-hidden rr-block relative bg-bgBase ${this.fullWidth ? 'w-full rounded shadow-lg' : 'min-h-[400px] resize min-w-[640px] max-w-[90vw] rounded-xl shadow-lg'}"
      id="replayerOuterContainer"
      style="height:${this.containerHeight + 132}px;${this.fullWidth ? '' : ` width:${this.containerWidth + this.activityWidth}px`}"
    >
      <!-- Intentional SE resize hint: the native handle still drives resize, this is just the affordance -->
      <div
        class="absolute bottom-0 right-0 w-3 h-3 pointer-events-none opacity-50"
        aria-hidden="true"
        style="background: linear-gradient(135deg, transparent 0 50%, var(--color-strokeStrong) 50% 60%, transparent 60% 70%, var(--color-strokeStrong) 70% 80%, transparent 80% 100%);"
      ></div>
      <div class="w-full flex flex-col justify-start shrink-1 min-w-0 overflow-hidden">
        <div class="bg-bgRaised w-full px-4 h-12 min-h-12 flex items-center border-b border-strokeWeak ${compactHeader ? 'gap-2' : 'gap-4'} cursor-move justify-between playerHeader">
          <!-- Identity block: who, when, how long, how many errors -->
          <div class="flex items-center gap-3 min-w-0 shrink">
            <div class="flex flex-col gap-1 min-w-0 leading-tight">
              <span class="text-sm font-semibold truncate" title=${this.userLabel() ?? 'Anonymous session — no user was identified when this was recorded'}>
                ${this.userLabel() ?? 'Anonymous session'}
              </span>
              <span class="text-2xs text-textWeak tabular-nums flex items-center gap-2 min-w-0">
                <span class="truncate" title="Session started">${this.formattedStartedAt()}</span>
                <span aria-hidden="true">·</span>
                <span title="Session duration" class="whitespace-nowrap">${SessionReplay.formatTime(this.metaData.totalTime || 0)}</span>
                ${this.consoleTypesCounts.error > 0
                  ? html`<span aria-hidden="true">·</span>
                      <button
                        @click=${() => {
                          if (this.activityWidth <= 0) this.activityWidth = 300;
                          this.jumpToNextError();
                        }}
                        class="rounded bg-fillError-weak px-1.5 py-0.5 text-textError font-medium whitespace-nowrap cursor-pointer hover:underline"
                        title="Jump to the next error and open the console"
                      >
                        ${this.consoleTypesCounts.error} error${this.consoleTypesCounts.error === 1 ? '' : 's'}
                      </button>`
                  : nothing}
                ${this.partialLoad
                  ? html`<span aria-hidden="true">·</span>
                      <span class="text-textWarning font-semibold whitespace-nowrap" title="Some of this recording couldn’t be loaded — playback may be incomplete">partial</span>`
                  : nothing}
              </span>
            </div>
            <!-- Copy / Share utilities: icon group, text labels collapse at narrow widths -->
            <div class="flex items-center gap-1 shrink-0 border-l border-strokeWeak pl-3">
              <button
                @click=${this.copySessionId}
                class="flex items-center gap-1.5 px-2 h-8 min-w-8 justify-center rounded-md cursor-pointer hover:bg-fillWeaker text-textWeak hover:text-textStrong text-2xs font-medium"
                title="Copy session ID"
                aria-label="Copy session ID"
              >
                ${faSprite_('copy', 'regular', 'w-3 h-3')}
                ${compactHeader
                  ? nothing
                  : html`<span class="whitespace-nowrap">${this.sessionIdCopied ? 'Copied' : 'Copy ID'}</span>`}
              </button>
              <button
                @click=${this.shareAtTimestamp}
                class="flex items-center gap-1.5 px-2 h-8 min-w-8 justify-center rounded-md cursor-pointer hover:bg-fillWeaker text-textWeak hover:text-textStrong text-2xs font-medium disabled:opacity-50 disabled:cursor-not-allowed"
                title="Copy a link that opens the player at this moment"
                aria-label="Copy moment link"
                ?disabled=${this.isLoading || !!this.loadError}
              >
                ${faSprite_('link-simple', 'regular', 'w-3 h-3')}
                ${compactHeader
                  ? nothing
                  : html`<span class="whitespace-nowrap">${this.momentLinkCopied ? 'Link copied' : 'Copy moment link'}</span>`}
              </button>
            </div>
          </div>

          <div class="flex items-center gap-1 text-xs font-medium shrink-0 whitespace-nowrap">
            <div class="dropdown" title="Playback speed (press &lt; or &gt; to step)">
              <div
                tabindex="0"
                role="button"
                aria-label="Playback speed"
                class="cursor-pointer flex items-center gap-1.5 h-8 px-2 rounded-md hover:bg-fillWeaker tabular-nums ${compactBtn} ${this.playSpeed !== 1 ? 'bg-fillBrand-weak text-textBrand' : 'text-textWeak'}"
              >
                ${faSprite_('gauge', 'regular', 'w-3 h-3')} ${compactHeader ? '' : 'Speed '}${this.playSpeed}×
              </div>
              <ul tabindex="0" class="dropdown-content menu bg-base-100 border text-xs rounded-box z-1 w-max p-2 shadow">
                ${SPEED_STEPS.map(
                  (s) =>
                    html`<li>
                      <button
                        class="px-4 rounded py-1 cursor-pointer hover:bg-fillWeak tabular-nums ${this.playSpeed === s
                          ? 'bg-fillBrand-strong text-textInverse-strong'
                          : ''}"
                        @click=${() => (this.playSpeed = s)}
                      >
                        ${s}×
                      </button>
                    </li>`
                )}
              </ul>
            </div>
            <button
              class="flex items-center cursor-pointer gap-1.5 h-8 px-2 rounded-md hover:bg-fillWeaker ${compactBtn} ${this.skipInactive ? 'bg-fillBrand-weak text-textBrand' : 'text-textWeak'}"
              title="Skip idle stretches longer than 2 seconds"
              aria-label="Skip idle"
              aria-pressed=${this.skipInactive}
              @click=${() => (this.skipInactive = !this.skipInactive)}
            >
              ${faSprite_('skip', 'regular', 'w-3 h-3')}
              ${compactHeader ? nothing : html`<span>Skip idle</span>`}
            </button>
            <button
              @click=${() => {
                this.activityWidth = this.activityWidth <= 0 ? 300 : 0;
              }}
              class="cursor-pointer flex items-center gap-1.5 h-8 px-2 rounded-md hover:bg-fillWeaker ${compactBtn} ${this.activityWidth > 0 ? 'bg-fillBrand-weak text-textBrand' : 'text-textWeak'}"
              title="Toggle the console panel (errors, warnings, logs)"
              aria-label=${compactHeader ? 'Console' : nothing}
              aria-pressed=${this.activityWidth > 0}
            >
              ${faSprite_('side-chevron-left-in-box', 'regular', 'w-3 h-3')}
              ${compactHeader ? nothing : html`<span>Console</span>`}
              ${this.consoleTypesCounts.error > 0
                ? html`<span class="text-textError tabular-nums">(${this.consoleTypesCounts.error})</span>`
                : nothing}
            </button>
            ${this.activityWidth === 0 && !this.fullWidth
              ? html`<button
                  class="hover:bg-fillWeak cursor-pointer"
                  @click=${this.closePlayerWindow}
                  title="Close player (Esc)"
                  aria-label="Close session player"
                >
                  ${faSprite_('circle-xmark', 'regular', 'w-4 h-4')}
                </button>`
              : nothing}
          </div>
        </div>
        <!-- End nav controls -->
        <div class="relative">
          <div class="border-b relative bg-black">
            <div
              class="player-frame border-y overflow-hidden"
              id="playerWrapper"
              style="height:${this.containerHeight}px; width:${this.containerWidth}px"
            ></div>
            <div
              class="absolute inset-0 flex items-center justify-center ${this.loadError || this.isLoading ? 'bg-black/75' : this.finished ? 'bg-black/40' : 'bg-black/25'} ${this.paused || this.finished || this.isLoading || this.loadError
                ? ''
                : 'hidden'}"
            >
              ${this.isLoading
                ? html`
                    <div class="flex flex-col items-center gap-3 text-center px-8" role="status" aria-live="polite">
                      <div class="flex items-center gap-2 text-base font-medium text-white">
                        <span class="inline-block h-2 w-2 rounded-full bg-white motion-safe:animate-pulse"></span>
                        Loading session recording
                      </div>
                      ${this.currentSessionId
                        ? html`<div class="text-xs text-white/70 tabular-nums">Session ${this.currentSessionId.slice(0, 8)}…</div>`
                        : nothing}
                    </div>
                  `
                : this.loadError
                ? html`
                    <div class="flex flex-col items-center gap-4 text-center px-8 max-w-lg" role="alert" aria-live="assertive">
                      ${faSprite_('triangle-exclamation', 'regular', 'w-10 h-10 text-textError')}
                      <div class="text-lg font-semibold text-white">Can’t play this session</div>
                      <div class="text-sm text-white/70">${this.loadError}</div>
                      <div class="flex items-center gap-2 mt-2">
                        <button
                          @click=${this.retryLoad}
                          class="flex items-center gap-1.5 px-3 py-1.5 rounded bg-white/10 hover:bg-white/20 text-sm font-medium text-white cursor-pointer"
                          title="Retry loading this session"
                        >
                          ${faSprite_('replay', 'regular', 'w-3.5 h-3.5')}
                          Retry
                        </button>
                        <button
                          @click=${this.copySessionId}
                          class="flex items-center gap-1.5 px-3 py-1.5 rounded bg-white/5 hover:bg-white/15 text-sm font-medium text-white/70 cursor-pointer"
                          title="Copy session ID"
                        >
                          ${faSprite_('copy', 'regular', 'w-3.5 h-3.5')}
                          ${this.sessionIdCopied ? 'Copied' : 'Copy session ID'}
                        </button>
                      </div>
                      ${this.currentSessionId
                        ? html`<div class="text-2xs text-white/70 font-mono tabular-nums select-all">${this.currentSessionId}</div>`
                        : nothing}
                    </div>
                  `
                : this.finished
                ? html`
                    <div class="flex flex-col items-stretch gap-4 max-w-sm w-full m-4 p-5 rounded-2xl border border-strokeWeak bg-bgRaised text-textStrong shadow-xl">
                      <div class="text-2xs uppercase tracking-wider text-textWeak font-semibold">End of session</div>
                      <div class="flex items-baseline gap-5 text-textStrong">
                        <div class="flex flex-col">
                          <span class="text-2xl font-semibold tabular-nums leading-none">${SessionReplay.formatTime(this.metaData.totalTime)}</span>
                          <span class="text-2xs uppercase tracking-wider text-textWeak mt-1">Duration</span>
                        </div>
                        <div class="flex flex-col">
                          <span class="text-2xl font-semibold tabular-nums leading-none ${this.consoleTypesCounts.error > 0 ? 'text-textError' : ''}">${this.consoleTypesCounts.error}</span>
                          <span class="text-2xs uppercase tracking-wider text-textWeak mt-1">Errors</span>
                        </div>
                        <div class="flex flex-col">
                          <span class="text-2xl font-semibold tabular-nums leading-none">${this.navMarkers.length + 1}</span>
                          <span class="text-2xs uppercase tracking-wider text-textWeak mt-1">Pages</span>
                        </div>
                      </div>
                      ${this.errorTicks.length > 0
                        ? html`<div class="flex flex-col gap-1 mt-1">
                            <div class="text-2xs uppercase tracking-wider text-textWeak font-semibold">Jump to error</div>
                            <div class="flex flex-wrap gap-1">
                              ${this.errorTicks.slice(0, 6).map(
                                (t, i) => html`<button
                                  @click=${() => this.goTo(t)}
                                  class="cursor-pointer flex items-center gap-1 px-2 py-1 rounded-md bg-fillError-weak hover:bg-fillWeak text-xs text-textError tabular-nums"
                                  title="Jump to error ${i + 1}"
                                >
                                  <span class="h-1.5 w-1.5 rounded-full bg-textError"></span>
                                  ${SessionReplay.formatTime(t)}
                                </button>`
                              )}
                              ${this.errorTicks.length > 6
                                ? html`<span class="text-xs text-textWeak px-1 self-center tabular-nums">+${this.errorTicks.length - 6} more</span>`
                                : nothing}
                            </div>
                          </div>`
                        : nothing}
                      <div class="flex flex-wrap gap-2 mt-1">
                        <button
                          @click=${() => this.goTo(0)}
                          class="flex-1 cursor-pointer flex items-center justify-center gap-2 px-3 py-2 rounded-lg bg-fillBrand-strong hover:brightness-110 text-sm font-medium text-white whitespace-nowrap"
                          title="Replay from the beginning (Home)"
                        >
                          ${faSprite_('replay', 'regular', 'w-3.5 h-3.5')}
                          Replay from start
                        </button>
                        <button
                          @click=${this.shareAtTimestamp}
                          class="cursor-pointer flex items-center justify-center gap-1.5 px-3 py-2 rounded-lg bg-fillWeaker hover:bg-fillWeak text-sm font-medium text-textStrong whitespace-nowrap"
                          title="Copy a link that opens the player at this moment"
                        >
                          ${faSprite_('link-simple', 'regular', 'w-3.5 h-3.5')}
                          ${this.momentLinkCopied ? 'Link copied' : 'Copy moment link'}
                        </button>
                      </div>
                    </div>
                  `
                : html`
                    <button
                      @click=${() => this.play()}
                      class="cursor-pointer text-white"
                      title="Resume playback"
                      aria-label="Resume playback"
                    >
                      ${faSprite_('p-play', 'regular', 'w-14 h-14')}
                    </button>
                  `}
            </div>
          </div>
          <div class="flex flex-col items-center w-full px-4 pt-3 pb-1 gap-1">
            <div
              id="progressBar"
              @mouseover=${this.handleTrickPlay}
              @mousemove=${this.handleTrickPlay}
              @mouseleave=${this.retirePreview}
              class="relative progress-container h-2.5 rounded-sm group bg-fillWeak w-full focus-within:outline-2 focus-within:outline-offset-4 focus-within:outline-strokeBrand-strong"
            >
              <div
                class="bg-bgInverse absolute text-sm font-medium rounded -translate-x-1/2 overflow-hidden border border-strokeStrong hidden group-hover:block"
                style="left:${(this.trickTarget / this.metaData.totalTime) * 100}%; top:-200px"
              >
                <div id="trickPlayerContainer" class="h-40 w-60 bg-black overflow-hidden"></div>
                <div class="text-textInverse-strong text-center w-full py-2 tabular-nums">${SessionReplay.formatTime(this.trickTarget)}</div>
              </div>
              <div class="relative h-full bg-fillBrand-strong rounded-sm" style="width:${(this.currentTime / (this.metaData.totalTime || 1)) * 100}%">
                <span class="absolute -right-1.5 h-3.5 w-3.5 top-1/2 -translate-y-1/2 rounded-full bg-fillBrand-strong ring-2 ring-bgBase shadow-sm"></span>
              </div>
              <input
                type="range"
                min="0"
                max=${this.metaData.totalTime}
                step="1"
                .value=${String(this.currentTime)}
                aria-label="Playback position"
                aria-valuetext=${`${SessionReplay.formatTime(this.currentTime)} of ${SessionReplay.formatTime(this.metaData.totalTime)}`}
                ?disabled=${this.isLoading || !!this.loadError || this.metaData.totalTime <= 0}
                @input=${(e: Event) => this.goTo((e.currentTarget as HTMLInputElement).valueAsNumber, this.paused)}
                class="absolute left-0 -top-2 w-full h-7 m-0 opacity-0 cursor-pointer"
              />
              <!-- Warning ticks: half-height amber, rendered beneath errors -->
              ${this.warnTicks.map(
                (t) => html`<span
                  class="absolute top-0 h-1/2 w-0.5 bg-fillWarning-strong pointer-events-none"
                  style="left:${(t / (this.metaData.totalTime || 1)) * 100}%"
                  title="Warning at ${SessionReplay.formatTime(t)}"
                ></span>`
              )}
              <!-- Error ticks: full-height red, sit on top -->
              ${this.errorTicks.map(
                (t) => html`<span
                  class="absolute top-0 h-full w-0.5 bg-textError pointer-events-none"
                  style="left:${(t / (this.metaData.totalTime || 1)) * 100}%"
                  title="Error at ${SessionReplay.formatTime(t)}"
                ></span>`
              )}
            </div>
            <!-- Navigation lane: page loads past the first meta event. Only
                 render when there are navs — otherwise we just add dead gutter -->
            ${this.navMarkers.length > 0
              ? html`<div class="relative w-full h-2" aria-hidden="true">
                  ${this.navMarkers.map(
                    (m) => html`<span
                      class="absolute top-0 h-1.5 w-px bg-strokeStrong pointer-events-none"
                      style="left:${(m.offset / (this.metaData.totalTime || 1)) * 100}%"
                      title="Page ${m.href} at ${SessionReplay.formatTime(m.offset)}"
                    ></span>`
                  )}
                </div>`
              : nothing}
            <div class="flex py-2 w-full items-center gap-3">
              <div
                class="w-24 shrink-0 text-xs flex gap-0.5 font-medium flex-nowrap tabular-nums"
                title="Current time / total session length"
                aria-label="Current time over total session length"
              >
                <span>${SessionReplay.formatTime(this.currentTime)}</span>
                <span>/</span>
                <span class="text-textWeak">${SessionReplay.formatTime(this.metaData.totalTime)}</span>
              </div>
              <div class="flex-1 gap-3 flex items-center justify-center">
                ${this.errorTicks.length > 0
                  ? html`<button
                      class="cursor-pointer flex items-center gap-1 text-textError disabled:opacity-30 disabled:cursor-not-allowed"
                      @click=${this.jumpToPrevError}
                      ?disabled=${!this.errorTicks.some((t) => t < this.currentTime - 250)}
                      title="Previous error (Shift+N)"
                      aria-label="Previous error"
                    >
                      ${faSprite_('chevron-left', 'regular', 'h-3.5 w-3.5')}
                      <span class="h-1.5 w-1.5 rounded-full bg-textError"></span>
                    </button>`
                  : nothing}
                <button
                  class="relative cursor-pointer"
                  @click=${() => this.goTo(this.currentTime - MS_10)}
                  title="Back 10 seconds (←)"
                  aria-label="Back 10 seconds"
                >
                  <span class="absolute top-1/2 left-1/2 -translate-x-1/2 -translate-y-1/2 font-semibold text-3xs">10</span>
                  ${faSprite_('time-skip', 'regular', 'h-5 w-5')}
                </button>
                ${this.finished
                  ? html`<button
                      class="flex justify-center cursor-pointer items-center"
                      @click=${() => this.goTo(0)}
                      title="Replay from start"
                      aria-label="Replay session from start"
                    >
                      ${faSprite_('replay', 'regular', 'h-5 w-5')}
                    </button>`
                  : html`
                      <button
                        class="flex justify-center cursor-pointer items-center"
                        @click=${() => this.paused ? this.play() : this.pause()}
                        title=${this.paused ? 'Play (Space)' : 'Pause (Space)'}
                        aria-label=${this.paused ? 'Play' : 'Pause'}
                      >
                        ${this.paused ? faSprite_('p-play', 'regular', 'h-5 w-5') : faSprite_('p-pause', 'regular', 'h-5 w-5')}
                      </button>
                    `}
                <button
                  class="relative cursor-pointer"
                  @click=${() => this.goTo(this.currentTime + MS_10)}
                  title="Forward 10 seconds (→)"
                  aria-label="Forward 10 seconds"
                >
                  <span class="absolute top-1/2 left-1/2 -translate-x-1/2 -translate-y-1/2 font-semibold text-3xs">10</span>
                  ${faSprite_('time-skip', 'regular', 'h-5 w-5 rotate-y-180')}
                </button>
                ${this.errorTicks.length > 0
                  ? html`<button
                      class="cursor-pointer flex items-center gap-1 text-textError disabled:opacity-30 disabled:cursor-not-allowed"
                      @click=${this.jumpToNextError}
                      ?disabled=${!this.errorTicks.some((t) => t > this.currentTime + 250)}
                      title="Next error (N)"
                      aria-label="Next error"
                    >
                      <span class="h-1.5 w-1.5 rounded-full bg-textError"></span>
                      ${faSprite_('chevron-right', 'regular', 'h-3.5 w-3.5')}
                    </button>`
                  : nothing}
              </div>
              <!-- Keyboard-shortcut hint: always-visible circular button so
                   touch users (who can't press ?) can still discover shortcuts,
                   and narrow embeds don't lose the affordance. Kept inside a
                   w-24 shrink-0 wrapper so the center cluster stays optically
                   centered at all widths. -->
              <div class="w-24 shrink-0 flex justify-end">
                <button
                  @click=${() => (this.showShortcuts = !this.showShortcuts)}
                  class="inline-flex items-center justify-center h-6 min-w-6 px-1.5 rounded-full border border-strokeWeak bg-fillWeak text-textWeak font-mono text-2xs tabular-nums cursor-pointer hover:bg-fillStrong/10 hover:text-textStrong hover:border-strokeStrong"
                  title="Keyboard shortcuts (?)"
                  aria-label="Show keyboard shortcuts"
                  aria-expanded=${this.showShortcuts}
                >
                  ?
                </button>
              </div>
            </div>
          </div>
        </div>
      </div>

      <div class="shrink-0 h-full relative flex items-start border-l" id="replay-activity-bar" style="width:${this.activityWidth}px">
        <div
          class="w-1 h-full absolute z-10 cursor-col-resize left-0 top-0 hover:bg-fillBrand-strong"
          @mousedown=${(e: MouseEvent) => {
            document.body.style.userSelect = 'none';
            this.startX = e.clientX;
          }}
        ></div>
        <div class="w-full h-full overflow-hidden">
          <div class="bg-bgRaised w-full px-3 h-12 min-h-12 cursor-move flex items-center border-b border-strokeWeak gap-3 justify-between playerHeader">
            <div class="flex flex-1 items-center justify-between gap-3 text-xs font-medium">
              <span class="font-semibold">Console</span>
              <div class="dropdown" title="Show or hide event levels">
                <div
                  tabindex="0"
                  role="button"
                  class="cursor-pointer flex items-center gap-1.5 h-8 px-2 rounded-md hover:bg-fillWeaker text-textWeak hover:text-textStrong"
                  aria-label="Filter console events by level"
                >
                  ${faSprite_('filter', 'regular', 'w-3 h-3')} Filter
                </div>
                <ul
                  tabindex="0"
                  class="dropdown-content menu flex flex-col gap-1 text-xs bg-base-100 border w-max rounded-box z-1 p-1 shadow"
                >
                  ${(
                    [
                      { label: 'Errors', idx: 0, count: this.consoleTypesCounts.error },
                      { label: 'Warnings', idx: 1, count: this.consoleTypesCounts.warn },
                      { label: 'Info', idx: 2, count: this.consoleTypesCounts.info },
                    ] as const
                  ).map(
                    ({ label, idx, count }) => html`
                      <li>
                        <button
                          class="px-4 py-1 flex items-center justify-between gap-4 rounded hover:bg-fillWeak ${this.consoleEventsEnable[idx] ? 'bg-fillBrand-weak text-textBrand' : 'text-textWeak'}"
                          @click=${() => this.toggleConsoleEvent(idx)}
                          title="${this.consoleEventsEnable[idx] ? 'Hide' : 'Show'} ${label.toLowerCase()}"
                          aria-pressed=${this.consoleEventsEnable[idx]}
                        >
                          <span>${this.consoleEventsEnable[idx] ? '✓ ' : ''}${label}</span>
                          <span class="tabular-nums text-textWeak">${count}</span>
                        </button>
                      </li>
                    `
                  )}
                </ul>
              </div>
            </div>
            ${this.activityWidth > 0 && !this.fullWidth
              ? html`<button
                  class="cursor-pointer hover:bg-fillWeak"
                  @click=${this.closePlayerWindow}
                  title="Close player"
                  aria-label="Close session player"
                >
                  ${faSprite_('circle-xmark', 'regular', 'w-4 h-4')}
                </button>`
              : nothing}
          </div>
          <div
            id="replay-console-events"
            class="flex flex-col h-full overflow-y-auto w-full overflow-x-hidden c-scroll scroll-smooth"
            style="height:calc(100% - 88px)"
          >
            ${this.consoleEvents.length === 0
              ? html`<div class="px-4 py-6 text-xs text-textWeak">
                  No console output captured in this session. Errors, warnings, and <code>console.*</code> calls made in the browser tab will appear here as the recording plays.
                </div>`
              : visibleConsoleEvents.length === 0
                ? html`<div class="px-4 py-6 space-y-2 text-xs text-textWeak" role="status">
                    <p>No events match these filters.</p>
                    <button type="button" class="btn btn-xs btn-ghost text-textBrand" @click=${() => (this.consoleEventsEnable = [true, true, true])}>Reset filters</button>
                  </div>`
                : visibleConsoleEvents.map((e) => this.displayConsoleEvent(e))}
          </div>
          <div class="flex items-center h-10 bg-fillWeak border-t">
            <button
              @click=${() => (this.syncScrolling = !this.syncScrolling)}
              class="text-xs font-semibold h-full px-2 cursor-pointer hover:bg-fillWeaker ${this.syncScrolling ? 'text-textBrand' : ''}"
              title="Automatically scroll this list to match the current playback time"
              aria-pressed=${this.syncScrolling}
            >
              ${this.syncScrolling ? '✓ ' : ''}Auto-follow playback
            </button>
          </div>
        </div>
      </div>
      ${this.showShortcuts ? this.renderShortcutsPanel() : nothing}
    </div>`;
  }
  // Keyboard cheatsheet — pinned over the player, dismissed by click-outside,
  // Esc, or the close button. Grouped so users can scan by intent, not by key.
  private renderShortcutsPanel() {
    const row = (keys: string[], label: string) => html`
      <div class="flex items-center justify-between gap-3 py-1">
        <span class="text-textStrong">${label}</span>
        <span class="flex items-center gap-1 shrink-0">
          ${keys.map(
            (k) => html`<kbd
              class="px-1.5 py-0.5 rounded border border-strokeStrong bg-fillWeak font-mono text-2xs tabular-nums text-textStrong"
              >${k}</kbd
            >`
          )}
        </span>
      </div>
    `;
    return html`
      <div
        class="absolute inset-0 flex items-center justify-center bg-black/50 z-20 p-6"
        role="dialog"
        aria-modal="true"
        aria-label="Keyboard shortcuts"
        @click=${(e: Event) => {
          if (e.target === e.currentTarget) this.showShortcuts = false;
        }}
      >
        <div
          class="bg-bgBase border border-strokeStrong rounded shadow-lg w-full max-w-lg max-h-full overflow-y-auto"
          @click=${(e: Event) => e.stopPropagation()}
        >
          <div class="flex items-baseline justify-between px-5 py-4 border-b">
            <div>
              <div class="text-2xs uppercase tracking-wider text-textWeak font-semibold">Reference</div>
              <div class="text-sm font-semibold text-textStrong">Keyboard shortcuts</div>
            </div>
            <button
              @click=${() => (this.showShortcuts = false)}
              class="text-textWeak hover:text-textStrong cursor-pointer"
              aria-label="Close shortcuts panel"
              title="Close (Esc)"
              autofocus
            >
              ${faSprite_('xmark', 'regular', 'w-4 h-4')}
            </button>
          </div>
          <div class="grid grid-cols-1 sm:grid-cols-2 gap-x-8 gap-y-5 px-5 py-4 text-xs">
            <section>
              <div class="text-2xs uppercase tracking-wider text-textWeak font-semibold mb-1.5">Playback</div>
              ${row(['Space', 'K'], 'Play / pause')}
              ${row(['Home'], 'Jump to start')}
              ${row(['End'], 'Jump to end')}
            </section>
            <section>
              <div class="text-2xs uppercase tracking-wider text-textWeak font-semibold mb-1.5">Seek</div>
              ${row(['←', 'J'], 'Back 10 seconds')}
              ${row(['→', 'L'], 'Forward 10 seconds')}
              ${row(['↑'], 'Back 30 seconds')}
              ${row(['↓'], 'Forward 30 seconds')}
              ${row(['0–9'], 'Jump to 0%, 10% … 90%')}
            </section>
            <section>
              <div class="text-2xs uppercase tracking-wider text-textWeak font-semibold mb-1.5">Speed</div>
              ${row(['<'], 'Slow down')}
              ${row(['>'], 'Speed up')}
            </section>
            <section>
              <div class="text-2xs uppercase tracking-wider text-textWeak font-semibold mb-1.5">Errors</div>
              ${row(['N'], 'Next error')}
              ${row(['Shift', 'N'], 'Previous error')}
            </section>
            <section class="sm:col-span-2">
              <div class="text-2xs uppercase tracking-wider text-textWeak font-semibold mb-1.5">Panel</div>
              ${row(['?'], 'Toggle this panel')}
              ${row(['Esc'], 'Close panel, then close player')}
            </section>
          </div>
          <div class="px-5 py-3 border-t text-2xs text-textWeak">
            Shortcuts follow YouTube and media-player conventions.
          </div>
        </div>
      </div>
    `;
  }
  createRenderRoot() {
    return this;
  }

  makeDraggable() {
    const element = this.containerId ? document.getElementById(this.containerId) : null;
    if (!element) return;
    const headers = element.querySelectorAll<HTMLElement>('.playerHeader');

    let isDragging = false;
    let offsetX: number, offsetY: number;

    const signal = this.abortController?.signal;
    headers.forEach((h) =>
      h.addEventListener('mousedown', (e: MouseEvent) => {
        isDragging = true;
        offsetX = e.clientX - element.getBoundingClientRect().left;
        offsetY = e.clientY - element.getBoundingClientRect().top;

        // Add temporary event listeners
        document.addEventListener('mousemove', onMouseMove, { signal });
        document.addEventListener('mouseup', onMouseUp, { signal });
        document.body.style.userSelect = 'none';
      }, { signal })
    );

    const onMouseMove = (e: MouseEvent) => {
      if (!isDragging) return;
      // Clamp drag so the user can always grab the header back: keep at least
      // 40px of the element on-screen horizontally, and never let the top edge
      // go above the viewport (otherwise the header is unreachable).
      const margin = 40;
      const maxLeft = window.innerWidth - margin;
      const maxTop = window.innerHeight - margin;
      const minLeft = margin - element.offsetWidth;
      const minTop = 0;
      const nextLeft = Math.min(Math.max(e.clientX - offsetX, minLeft), maxLeft);
      const nextTop = Math.min(Math.max(e.clientY - offsetY, minTop), maxTop);
      element.style.left = nextLeft + 'px';
      element.style.top = nextTop + 'px';
    };

    const onMouseUp = () => {
      isDragging = false;
      document.body.style.userSelect = '';
      document.removeEventListener('mousemove', onMouseMove);
      document.removeEventListener('mouseup', onMouseUp);
    };
  }
}
