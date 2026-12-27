open! Core

let check_js =
  {|(() => {
  const MAX_ITEMS = 20;
  const cssPath = (el) => {
    if (!el || el.nodeType !== 1) return "";
    if (el.id) return "#" + CSS.escape(el.id);
    const parts = [];
    let cur = el;
    for (let depth = 0; cur && cur.nodeType === 1 && depth < 4; depth++) {
      let part = cur.tagName.toLowerCase();
      if (cur.classList && cur.classList.length > 0) {
        part += "." + Array.from(cur.classList).slice(0, 2).map((c) => CSS.escape(c)).join(".");
      }
      parts.unshift(part);
      cur = cur.parentElement;
    }
    return parts.join(" > ");
  };

  const docEl = document.documentElement;
  const scrollWidth = docEl ? docEl.scrollWidth : 0;
  const clientWidth = docEl ? docEl.clientWidth : 0;
  const overflowPx = Math.max(0, scrollWidth - clientWidth);
  const overflowOffenders = [];
  if (overflowPx > 1) {
    for (const el of Array.from(document.querySelectorAll("body *"))) {
      if (overflowOffenders.length >= 10) break;
      const st = getComputedStyle(el);
      if (!st || st.display === "none" || st.visibility === "hidden") continue;
      const r = el.getBoundingClientRect();
      if (r.width > 0 && r.height > 0 && r.right > clientWidth + 1) {
        overflowOffenders.push({
          selector: cssPath(el),
          right: Math.round(r.right),
          overflow_px: Math.round(r.right - clientWidth),
        });
      }
    }
  }

  const brokenImages = [];
  for (const img of Array.from(document.querySelectorAll("img"))) {
    if (brokenImages.length >= MAX_ITEMS) break;
    const st = getComputedStyle(img);
    if (!st || st.display === "none" || st.visibility === "hidden") continue;
    if (img.complete && img.naturalWidth === 0) {
      brokenImages.push({
        selector: cssPath(img),
        src: (img.getAttribute("src") || "").slice(0, 200),
        alt: (img.getAttribute("alt") || "").slice(0, 80),
      });
    }
  }

  const interactiveSel = "a[href], button, input:not([type='hidden']), select, textarea, [role='button'], [role='link'], [tabindex]:not([tabindex='-1'])";
  const occludedInteractives = [];
  const zeroSizeInteractives = [];
  const missingLabels = [];
  const vw = window.innerWidth || clientWidth;
  const vh = window.innerHeight || (docEl ? docEl.clientHeight : 0);

  const hasAccessibleName = (el) => {
    if ((el.getAttribute("aria-label") || "").trim()) return true;
    const labelledBy = (el.getAttribute("aria-labelledby") || "").trim();
    if (labelledBy) {
      for (const id of labelledBy.split(/\s+/)) {
        const ref = document.getElementById(id);
        if (ref && (ref.textContent || "").trim()) return true;
      }
    }
    if ((el.getAttribute("title") || "").trim()) return true;
    if ((el.getAttribute("placeholder") || "").trim()) return true;
    const tag = el.tagName.toLowerCase();
    if (tag === "input" || tag === "select" || tag === "textarea") {
      if (el.id) {
        const lbl = document.querySelector(`label[for="${CSS.escape(el.id)}"]`);
        if (lbl && (lbl.textContent || "").trim()) return true;
      }
      const parentLabel = el.closest("label");
      if (parentLabel && (parentLabel.textContent || "").trim()) return true;
      if (tag === "input" && (el.type === "submit" || el.type === "button" || el.type === "reset") && (el.value || "").trim()) return true;
      return false;
    }
    if ((el.textContent || "").trim()) return true;
    const imgAlt = el.querySelector("img[alt]");
    if (imgAlt && (imgAlt.getAttribute("alt") || "").trim()) return true;
    return false;
  };

  for (const el of Array.from(document.querySelectorAll(interactiveSel))) {
    const st = getComputedStyle(el);
    if (!st || st.display === "none" || st.visibility === "hidden" || st.opacity === "0") continue;
    const r = el.getBoundingClientRect();
    if (r.width === 0 || r.height === 0) {
      if (zeroSizeInteractives.length < MAX_ITEMS) {
        zeroSizeInteractives.push({
          selector: cssPath(el),
          tag: el.tagName.toLowerCase(),
          text: (el.textContent || "").trim().slice(0, 60),
        });
      }
      continue;
    }
    const cx = r.left + r.width / 2;
    const cy = r.top + r.height / 2;
    if (cx >= 0 && cy >= 0 && cx < vw && cy < vh && occludedInteractives.length < MAX_ITEMS) {
      const hit = document.elementFromPoint(cx, cy);
      if (hit && hit !== el && !el.contains(hit) && !hit.contains(el)) {
        occludedInteractives.push({
          selector: cssPath(el),
          occluded_by: cssPath(hit),
          text: (el.textContent || "").trim().slice(0, 60),
          center: { x: Math.round(cx), y: Math.round(cy) },
        });
      }
    }
    if (missingLabels.length < MAX_ITEMS && !hasAccessibleName(el)) {
      missingLabels.push({
        selector: cssPath(el),
        tag: el.tagName.toLowerCase(),
      });
    }
  }

  return {
    url: location.href,
    title: document.title || "",
    viewport: { width: vw, height: vh },
    horizontal_overflow: {
      overflow: overflowPx > 1,
      scroll_width: scrollWidth,
      client_width: clientWidth,
      overflow_px: overflowPx,
      offenders: overflowOffenders,
    },
    broken_images: brokenImages,
    occluded_interactives: occludedInteractives,
    zero_size_interactives: zeroSizeInteractives,
    missing_labels: missingLabels,
  };
})()|}
;;

let annotate_install_js entries_json =
  Printf.sprintf
    {|(() => {
  const existing = document.querySelector("[data-ixprobe-overlay='1']");
  if (existing) existing.remove();
  const entries = %s;
  const root = document.createElement("div");
  root.setAttribute("data-ixprobe-overlay", "1");
  root.style.cssText = "position:fixed;inset:0;pointer-events:none;z-index:2147483647;";
  for (const item of entries) {
    const box = document.createElement("div");
    box.style.cssText = `position:fixed;left:${item.x}px;top:${item.y}px;width:${item.w}px;height:${item.h}px;border:2px solid #e11d48;box-sizing:border-box;pointer-events:none;`;
    const badge = document.createElement("span");
    badge.textContent = item.ref;
    badge.style.cssText = "position:absolute;left:-2px;top:-18px;background:#e11d48;color:#fff;font:bold 11px/16px monospace;padding:0 4px;border-radius:2px;";
    box.appendChild(badge);
    root.appendChild(box);
  }
  (document.body || document.documentElement).appendChild(root);
  return entries.length;
})()|}
    entries_json
;;

let annotate_remove_js =
  {|(() => {
  const existing = document.querySelector("[data-ixprobe-overlay='1']");
  if (existing) existing.remove();
  return true;
})()|}
;;

let inspect_element_js =
  {|function() {
  const el = this;
  const r = el.getBoundingClientRect();
  const st = getComputedStyle(el);
  const keys = [
    "display", "position", "visibility", "opacity", "zIndex",
    "overflow", "overflowX", "overflowY",
    "flexDirection", "justifyContent", "alignItems", "gap",
    "gridTemplateColumns", "width", "height", "margin", "padding",
    "color", "backgroundColor", "fontSize", "fontFamily", "lineHeight"
  ];
  const computed = {};
  for (const k of keys) {
    if (st[k] !== undefined && st[k] !== "") computed[k] = st[k];
  }
  return {
    tag: el.tagName ? el.tagName.toLowerCase() : "",
    id: el.id || "",
    classes: el.classList ? Array.from(el.classList).slice(0, 12) : [],
    text: (el.innerText || el.textContent || "").trim().slice(0, 200),
    bbox: {
      x: Math.round(r.left),
      y: Math.round(r.top),
      width: Math.round(r.width),
      height: Math.round(r.height)
    },
    scroll: {
      scroll_width: el.scrollWidth || 0,
      client_width: el.clientWidth || 0,
      scroll_height: el.scrollHeight || 0,
      client_height: el.clientHeight || 0,
      overflow_x: (el.scrollWidth || 0) > (el.clientWidth || 0) + 1,
      overflow_y: (el.scrollHeight || 0) > (el.clientHeight || 0) + 1
    },
    in_viewport: r.bottom > 0 && r.right > 0 && r.top < window.innerHeight && r.left < window.innerWidth,
    computed
  };
}|}
;;
