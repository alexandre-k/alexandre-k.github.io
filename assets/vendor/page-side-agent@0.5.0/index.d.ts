// Types for page-side-agent.

/** The panel's words. Every one can be changed or translated. */
export interface Labels {
  title: string; subtitle: string; close: string; beside: string; settings: string; settingsNote: string;
  done: string; resize: string; resizeV: string; dragV: string; dragH: string; advanced: string;
  howItWorks: string; answersWith: string; change: string; modelUnset: string;
  instructions: string; clearAll: string; clearAllConfirm: string; cleared: string; devWhy: string;
  privacy: string; connecting: string; failed: string; working: string; needModel: string; modelErr: string;
  ready: string; placeholder: string; technical?: string;
  chats: string; newChat: string; searchChats: string; select: string; selectAll: string; selectedCount: string;
  exportBtn: string; deleteBtn: string; cancel: string; emptyHistory: string; emptySearch: string; clearSearch: string;
  exportTitle: string; exportSub: string; exportTabWiki: string; exportTabMd: string;
  exportAppLabel: string; exportDestLabel: string; exportOnePage: string;
  copyMarkdown: string; downloadMarkdown: string; downloadAllMarkdown: string; copiedMarkdown: string; exportedToast: string; deletedToast: string;
  deleteConfirmTitle: string; deleteConfirmBody: string; openHistory: string; backToChat: string; exportActive: string;
}

/** A setup: where requests go, the key they carry and the model they ask for. */
export interface LlmSetup { router?: string; model?: string; key?: string }

/** What the panel gives a provider's mount(). */
export interface ProviderContext {
  engine: any;
  manifest: any;
  /** The site's name, from its manifest. */
  siteName: string;
  /** The sign-in that the provider's finishSignIn() ended as the page loaded, or null. */
  signInResult: any | null;
  /** The setup saved in this browser (or applied in this tab). */
  savedSetup: () => LlmSetup;
  /** Whether a router is the route this site pays for, which never takes a visitor's key. */
  isSiteRoute: (router: string) => boolean;
  /** Use a setup in this tab only. False when it was refused. */
  applySetup: (setup: LlmSetup) => boolean;
  /** Keep a setup in this browser and use it. False when it was refused. */
  saveSetup: (setup: LlmSetup, opts?: { name?: string }) => boolean;
  /** Use the setup saved in this browser again, after the provider saved one itself. */
  useSaved: () => void;
  /** Say in the chat that the visitor is connected, and go back to it. */
  connected: (info?: { name?: string; model?: string }) => void;
  openSettings: () => void;
  closeSettings: () => void;
  setHint: (text?: string, cls?: string) => void;
}

/**
 * An AI provider: what fills Assistant settings. page-side-agent depends on none; the
 * built-in one is ownServerProvider(), and connectLlmProvider() wraps connect-llm-provider.
 */
export interface Provider {
  name?: string;
  /** How the panel tells the visitor to start, in the provider's words. */
  setupMessage?: string;
  /** Draw the picker. Called once, when the assistant first opens. */
  mount(container: HTMLElement, context: ProviderContext): void;
  /** End a sign-in this tab started, before the assistant boots. */
  finishSignIn?(): Promise<any | null>;
  /** Whether this page load is the end of a sign-in, so the panel opens by itself. */
  returningFromSignIn?(location: { search: string }, sessionStorage: Pick<Storage, "getItem">): boolean;
}

/** The built-in provider: a form for an OpenAI-compatible server. */
export function ownServerProvider(opts?: { router?: string; model?: string }): Provider;

/**
 * connect-llm-provider as the provider (from "page-side-agent/connect-llm-provider").
 * Pass the module in: connectLlmProvider(await import("connect-llm-provider"), { wallet }).
 */
export function connectLlmProvider(clp: any, opts?: { wallet?: { app: string } | null; ownProviders?: string[] }): Provider;

export interface ExportPayload {
  app: string;
  destination: string;
  onePagePerChat: boolean;
  chats: Array<{ id?: string; title: string; updatedAt?: number; messages?: Array<{ role: string; text: string; at?: number }> }>;
  markdown: string;
}

export const LABELS: Labels;

/** A one-tap question at the top of the chat. */
export interface Starter {
  label: string;
  /** Sent as the question (the label when left out). */
  prompt?: string;
  /** Run instead of asking. */
  run?: (panel: SidePanel) => void;
}

/** The confirmation dialog's words for one irreversible action. */
export interface DialogWords { title: string; sentence: string; confirm: string; decline: string; }

export interface PanelOptions {
  /** What the assistant is called: the panel's title. */
  name?: string;
  labels?: Partial<Labels>;
  /** Prefix of what the panel keeps in localStorage ("psa"). */
  storageKey?: string;
  /** Where the panel goes (document.body). */
  container?: Element;
  /** A button, or its selector, that opens and closes the panel. */
  opener?: string | Element;
  /** Primary accent color (sets --psa-accent). */
  accent?: string;
  /** Color scheme override ("auto" | "light" | "dark"). */
  theme?: "auto" | "light" | "dark";
  /** Default panel width in px when no saved width exists. */
  defaultWidth?: number;
  /** Outer margin around the panel on mobile (<= 720px), e.g. "12px" or 16. */
  mobileMargin?: string | number;
  /** Show the conversation history sidebar (default true). */
  showHistory?: boolean;
  /** Show the small copy button on chat messages (default true). */
  showCopy?: boolean;
  /** Optional handler invoked when exporting chats from the Export & share dialog. */
  onExport?: (payload: ExportPayload) => boolean | void | Promise<boolean | void>;
  /** Nodes added to the settings sheet, under the AI choice. */
  settingsExtra?: Node[];
  document?: Document;
  onOpen?: () => void;
}

export interface SidePanelOptions extends PanelOptions {
  /** The folder with agent-manifest.json and the network (the page's own folder). */
  agentBase?: string;
  /** The chat's first message once it can answer. */
  greeting?: string;
  /** A sentence on the welcome card above the starters. */
  welcome?: string;
  starters?: Starter[];
  dialogs?: Record<string, DialogWords>;
  /** Details by label for the dialog, or {refusal} to refuse the action before asking. */
  reviewDetails?: (action: string, args: any) => Record<string, string> | { refusal: string } | undefined;
  /** Run before any partner site is contacted. If it throws, partner calls are refused. */
  guard?: (engine: any) => Promise<void> | void;
  /** Readable names for "How this answer was made", or false to leave it out. */
  provenance?: false | { siteName?: string; agents?: Record<string, string>; tools?: Record<string, string | null> };
  /** The AI provider that fills Assistant settings (default: ownServerProvider()). */
  provider?: Provider | null;
  /**
   * A callback that draws your own picker in Assistant settings, or `false` for none.
   * Shorthand for provider: { mount: callback }.
   */
  renderProvider?: false | ((container: HTMLElement, context: ProviderContext) => void);
  /**
   * Partners the assistant may ask, each after the visitor's OK: an MCP server (`mcp`) or
   * another site's agent network (`network`), and when to use it (`use`).
   */
  partners?: Array<{ name: string; mcp?: string; network?: string; use?: string }>;
  /**
   * Whether visitors may add partner sites of their own in the settings (true). Each one
   * still needs the visitor's OK before every contact.
   */
  visitorPartners?: boolean;
  sandboxWorkerUrl?: string;
  /** Each turn's record: question, steps, reply or error, seconds. Never the key. */
  onTurn?: (detail: Record<string, unknown>) => void;
  onReady?: (engine: any) => void;
  /** Open by itself when the page is the end of a sign-in (true). */
  openOnSignIn?: boolean;
}

export class SidePanel {
  constructor(options?: PanelOptions);
  root: HTMLElement;
  labels: Labels;
  readonly isOpen: boolean;
  open(): void;
  close(): void;
  toggle(): void;
  settings(open: boolean, focusIn?: Element | null): void;
  setWidth(px: number): void;
  setHeight(vh: number): void;
  clearChats(): number;
  setAccent(color: string): void;
  setTheme(mode: "auto" | "light" | "dark"): void;
  setShowHistory(show: boolean): void;
  setDefaultWidth(px: number | string | null): void;
  setMobileMargin(value: string | number | null): void;
  setShowCopy(show: boolean): void;
  setSelectMode(on: boolean): void;
  renderHistory(): void;
  status(): "busy" | "warn" | "ok" | null;
  say(text: string, state?: "busy" | "warn" | "ok"): void;
  destroy(): void;
}

export interface SidePanelApi {
  panel: SidePanel;
  /** Open the panel; with text, put it in the chat box. Resolves to the engine, or null. */
  open(prefill?: string): Promise<any | null>;
  close(): void;
  toggle(): void;
  ready(): Promise<any | null>;
  destroy(): void;
  readonly engine: any | null;
}

export function createSidePanel(options?: SidePanelOptions): SidePanelApi;
export default createSidePanel;
export function returningFromSignIn(loc: { search: string }, store: Pick<Storage, "getItem">, provider?: Provider | null): boolean;
export function buildPanel(doc: Document, labels: Labels, extra?: Node[]): HTMLElement;
export function mountAgent(panel: SidePanel, options?: SidePanelOptions): Promise<{ engine: any; trace: any; actions: any } | { relayed: true } | null>;
export function drawStarters(panel: SidePanel, welcome: string, starters?: Starter[]): void;
export function dialogContent(item: { action: string; origin: string; effect: string; arguments: any }, dialogs: Record<string, DialogWords>, reviewDetails?: SidePanelOptions["reviewDetails"]): DialogWords & { details: Record<string, string>; refusal?: string; exact: string };
export function openDialog(doc: Document, content: ReturnType<typeof dialogContent>, technical?: string): Promise<boolean>;
export function clamp(n: number, lo: number, hi: number): number;
export function drawerMax(viewport: number): number;
export function fill(text: string, values?: Record<string, unknown>): string;
export const DRAWER_MIN: number;
export const DRAWER_MAX: number;
export const SHEET_MIN: number;
export const SHEET_MAX: number;

/** <page-side-agent>. */
export class PageSideAgentElement extends HTMLElement {
  labels?: Partial<Labels>;
  starters?: Starter[];
  dialogs?: Record<string, DialogWords>;
  reviewDetails?: SidePanelOptions["reviewDetails"];
  guard?: SidePanelOptions["guard"];
  provider?: SidePanelOptions["provider"];
  partners?: SidePanelOptions["partners"];
  visitorPartners?: SidePanelOptions["visitorPartners"];
  provenance?: SidePanelOptions["provenance"];
  onTurn?: SidePanelOptions["onTurn"];
  onExport?: SidePanelOptions["onExport"];
  renderProvider?: SidePanelOptions["renderProvider"];
  welcome?: string;
  greeting?: string;
  open(prefill?: string): Promise<any | null>;
  close(): void;
  toggle(): void;
  readonly engine: any | null;
  readonly panel: SidePanel | null;
}

/** Register the element, under "page-side-agent" or a tag of your own. */
export function definePageSideAgent(tag?: string): typeof PageSideAgentElement;

declare global {
  interface HTMLElementTagNameMap { "page-side-agent": PageSideAgentElement; }
}
