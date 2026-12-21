import $ from "jquery";
import { isBS3 } from "../utils";

const tabToggle = '.nav a[data-toggle="tab"], .nav a[data-toggle="pill"]';
const activePanel = '.tab-content > .tab-pane.active[role="tabpanel"]';

// Descend through wrappers and skip hidden content. Text before a control
// needs a panel focus stop even if another element in the panel is tabbable.
function startsWithTabStop(container: Element): boolean | undefined {
  for (const child of container.childNodes) {
    if (child.nodeType === Node.TEXT_NODE && child.textContent?.trim()) {
      return false;
    }
    if (!(child instanceof Element)) continue;

    const style = window.getComputedStyle(child);
    if (
      style.display === "none" ||
      style.visibility !== "visible" ||
      child.matches('[inert], [aria-hidden="true"]')
    ) {
      continue;
    }
    if (
      (child instanceof HTMLElement || child instanceof SVGElement) &&
      child.tabIndex >= 0 &&
      !child.matches(":disabled")
    ) {
      return true;
    }
    if (
      child.matches(
        "button, input, select, textarea, img, svg, iframe, video, canvas",
      )
    ) {
      return false;
    }
    const nested = startsWithTabStop(child);
    if (nested !== undefined) return nested;
  }
  return undefined;
}

function updatePanelTabIndex(panel: Element): void {
  if (panel instanceof HTMLElement && panel.matches(activePanel)) {
    panel.tabIndex = startsWithTabStop(panel) === true ? -1 : 0;
  }
}

function updateTabPanel(tab: HTMLElement): void {
  const panelId = tab.getAttribute("aria-controls");
  const panel = panelId ? document.getElementById(panelId) : null;
  if (panel) updatePanelTabIndex(panel);
}

function initializeTabPanelFocus(): void {
  if (!isBS3()) return;

  document.querySelectorAll(activePanel).forEach(updatePanelTabIndex);
  $(document).on("shown.bs.tab", tabToggle, function () {
    // The Bootstrap 3 accessibility plugin sets tabindex after emitting
    // shown.bs.tab. Apply Shiny's focus order once that handler is done.
    queueMicrotask(() => updateTabPanel(this));
  });
  // The panel may have changed since activation, for example via renderUI().
  $(document).on("keydown", tabToggle, function (event) {
    if (event.key === "Tab" && !event.shiftKey) updateTabPanel(this);
  });
  $(document).on("keydown", activePanel, function (event) {
    if (event.key === "Tab" && event.shiftKey) updatePanelTabIndex(this);
  });
}

export { initializeTabPanelFocus };
