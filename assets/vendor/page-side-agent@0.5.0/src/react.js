// page-side-agent/react: <PageSideAgent>, for React 18 and 19.
//
//   import { PageSideAgent } from "page-side-agent/react";
//   <PageSideAgent name="Ask about my work" opener="#ask" agentBase="/agent/" starters={[...]} />
//
// It draws the <page-side-agent> custom element and sets the options that are not text
// as properties. A ref gives the element (open(), close(), toggle(), engine).
import { createElement, forwardRef, useImperativeHandle, useLayoutEffect, useRef } from "react";
import { definePageSideAgent } from "./element.js";

const PROPS = ["labels", "starters", "dialogs", "reviewDetails", "guard", "provider", "provenance", "onTurn", "onExport", "renderProvider", "sandboxWorkerUrl", "partners"];
const EVENTS = { onOpen: "psa-open", onClose: "psa-close", onReady: "psa-ready" };

/**
 * :param props.tag: The element's tag ("page-side-agent"), if you registered your own.
 * :param props.settings: React nodes for the settings sheet, under the AI choice.
 * :param props.open: True opens the panel, false closes it.
 * Every other prop is an option of createSidePanel(); see the README.
 */
export const PageSideAgent = forwardRef(function PageSideAgent(props, ref) {
  const { tag = "page-side-agent", name, subtitle, agentBase, opener, welcome, greeting, storageKey, accent, theme, defaultWidth, mobileMargin, noHistory, noCopy, noProvenance, open, settings } = props;
  const el = useRef(null);
  if (typeof window !== "undefined") definePageSideAgent(tag);
  useImperativeHandle(ref, () => el.current, []);
  // Before the element builds its panel (it waits a microtask after being added).
  useLayoutEffect(() => {
    for (const k of PROPS) if (props[k] !== undefined) el.current[k] = props[k];
  });
  useLayoutEffect(() => {
    const node = el.current;
    const off = [];
    for (const [prop, type] of Object.entries(EVENTS)) {
      const fn = props[prop];
      if (!fn) continue;
      const handler = (e) => fn(type === "psa-ready" ? e.detail.engine : e);
      node.addEventListener(type, handler);
      off.push(() => node.removeEventListener(type, handler));
    }
    return () => off.forEach((f) => f());
  }, [props.onOpen, props.onClose, props.onReady]);
  useLayoutEffect(() => {
    if (open === undefined) return;
    const node = el.current;
    queueMicrotask(() => (open ? node.open() : node.close()));
  }, [open]);
  const attrs = {
    ref: el,
    name,
    subtitle,
    "agent-base": agentBase,
    opener,
    welcome,
    greeting,
    "storage-key": storageKey,
    accent,
    theme,
    "default-width": defaultWidth !== undefined ? String(defaultWidth) : undefined,
    "mobile-margin": mobileMargin !== undefined ? String(mobileMargin) : undefined,
    "no-history": noHistory ? "" : undefined,
    "no-copy": noCopy ? "" : undefined,
    "no-provenance": noProvenance ? "" : undefined,
  };
  return createElement(tag, attrs, settings ? createElement("div", { slot: "settings" }, settings) : null);
});

export default PageSideAgent;
