import type { DefineComponent } from "vue";
import type { SidePanelOptions } from "./index.js";

export interface PageSideAgentProps extends Omit<SidePanelOptions, "container" | "settingsExtra" | "document" | "onOpen" | "onReady" | "opener" | "showHistory"> {
  tag?: string;
  subtitle?: string;
  opener?: string;
  accent?: string;
  theme?: "auto" | "light" | "dark";
  defaultWidth?: number | string;
  mobileMargin?: number | string;
  noHistory?: boolean;
  noCopy?: boolean;
  noProvenance?: boolean;
  open?: boolean;
}

/** Emits open, close, ready (the engine) and export (ExportPayload). The default slot goes into the settings sheet. */
export const PageSideAgent: DefineComponent<PageSideAgentProps>;
export default PageSideAgent;
