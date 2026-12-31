import type { ForwardRefExoticComponent, ReactNode, RefAttributes } from "react";
import type { PageSideAgentElement, SidePanelOptions } from "./index.js";

export interface PageSideAgentProps extends Omit<SidePanelOptions, "container" | "settingsExtra" | "document" | "onOpen" | "onReady" | "opener" | "showHistory"> {
  /** The element's tag, if you registered your own. */
  tag?: string;
  subtitle?: string;
  /** A selector for the button that opens and closes the panel. */
  opener?: string;
  /** Primary accent color override (CSS color). */
  accent?: string;
  /** Color mode override ("auto" | "light" | "dark"). */
  theme?: "auto" | "light" | "dark";
  /** Default panel width in px when no saved width exists. */
  defaultWidth?: number;
  /** Outer margin around the panel on mobile (<= 720px), e.g. "12px" or 16. */
  mobileMargin?: string | number;
  /** Hide the conversation history sidebar. */
  noHistory?: boolean;
  /** Hide the small copy button on chat messages. */
  noCopy?: boolean;
  noProvenance?: boolean;
  /** True opens the panel, false closes it. */
  open?: boolean;
  /** Shown in the settings sheet, under the AI choice. */
  settings?: ReactNode;
  onOpen?: (e: Event) => void;
  onClose?: (e: Event) => void;
  onReady?: (engine: any) => void;
}

export const PageSideAgent: ForwardRefExoticComponent<PageSideAgentProps & RefAttributes<PageSideAgentElement>>;
export default PageSideAgent;
