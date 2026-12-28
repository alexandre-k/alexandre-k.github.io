// page-side-agent/vue: <PageSideAgent>, for Vue 3.
//
//   import { PageSideAgent } from "page-side-agent/vue";
//   <PageSideAgent name="Ask about my work" opener="#ask" agent-base="/agent/" :starters="starters" />
//
// It draws the <page-side-agent> custom element and sets the options that are not text
// as properties. The default slot goes into the settings sheet. Expose: open(), close(),
// toggle(), element().
import { defineComponent, h, onMounted, ref, watch } from "vue";
import { definePageSideAgent } from "./element.js";

const PROPS = ["labels", "starters", "dialogs", "reviewDetails", "guard", "provider", "provenance", "onTurn", "onExport", "renderProvider", "sandboxWorkerUrl", "partners"];

export const PageSideAgent = defineComponent({
  name: "PageSideAgent",
  props: {
    tag: { type: String, default: "page-side-agent" },
    name: String,
    subtitle: String,
    agentBase: String,
    opener: String,
    welcome: String,
    greeting: String,
    storageKey: String,
    accent: String,
    theme: String,
    defaultWidth: [Number, String],
    mobileMargin: [Number, String],
    noHistory: Boolean,
    noCopy: Boolean,
    noProvenance: Boolean,
    open: { type: Boolean, default: undefined },
    labels: Object,
    starters: Array,
    dialogs: Object,
    reviewDetails: Function,
    guard: Function,
    provider: Object,
    provenance: [Object, Boolean],
    onTurn: Function,
    onExport: Function,
    renderProvider: [Function, Boolean],
    partners: Array,
    sandboxWorkerUrl: String,
  },
  emits: ["open", "close", "ready", "export"],
  setup(props, { emit, slots, expose }) {
    if (typeof window !== "undefined") definePageSideAgent(props.tag);
    const el = ref(null);
    const push = () => { for (const k of PROPS) if (props[k] !== undefined) el.value[k] = props[k]; };
    // Vue sets these before the element is added, so the element's first build sees them.
    onMounted(() => {
      push();
      if (props.open) queueMicrotask(() => el.value.open());
    });
    watch(() => PROPS.map((k) => props[k]), push);
    watch(() => props.open, (v) => { if (v) el.value.open(); else if (v === false) el.value.close(); });
    expose({
      open: (text) => el.value.open(text),
      close: () => el.value.close(),
      toggle: () => el.value.toggle(),
      element: () => el.value,
    });
    return () => h(props.tag, {
      ref: el,
      name: props.name,
      subtitle: props.subtitle,
      "agent-base": props.agentBase,
      opener: props.opener,
      welcome: props.welcome,
      greeting: props.greeting,
      "storage-key": props.storageKey,
      accent: props.accent,
      theme: props.theme,
      "default-width": props.defaultWidth !== undefined ? String(props.defaultWidth) : undefined,
      "mobile-margin": props.mobileMargin !== undefined ? String(props.mobileMargin) : undefined,
      "no-history": props.noHistory ? "" : undefined,
      "no-copy": props.noCopy ? "" : undefined,
      "no-provenance": props.noProvenance ? "" : undefined,
      onPsaOpen: () => emit("open"),
      onPsaClose: () => emit("close"),
      onPsaReady: (e) => emit("ready", e.detail.engine),
      onPsaExport: (e) => emit("export", e.detail),
    }, slots.default ? [h("div", { slot: "settings" }, slots.default())] : []);
  },
});

export default PageSideAgent;
