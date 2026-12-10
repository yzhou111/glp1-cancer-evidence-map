function (map, x, regions) {
  if (map.removeCountryHover) map.removeCountryHover();

  const style = document.createElement("style");
  style.textContent = `
    .affiliation-world-map { position: relative; }
    .affiliation-world-map .choroplethlocation,
    .affiliation-world-map .scattergeo .point,
    .affiliation-world-map .magnified-country { pointer-events: visiblePainted; }
    .affiliation-world-map .magnified-country { cursor: pointer; }
    .affiliation-world-map .country-hover-source {
      fill: white !important; stroke: white !important; pointer-events: none;
    }
    .affiliation-world-map .country-tooltip {
      position: absolute; z-index: 5; pointer-events: none; padding: 6px 10px;
      color: #fff; background: #18354e; border-radius: 4px; font-size: 13px;
      line-height: 1.45; white-space: pre-line; box-shadow: 0 2px 7px #15384c33;
    }`;
  const tooltip = document.createElement("div");
  tooltip.className = "country-tooltip";
  tooltip.hidden = true;
  map.classList.add("affiliation-world-map");
  map.append(style, tooltip);

  let source, overlay, down;
  function clear() {
    if (overlay) overlay.remove();
    if (source) source.classList.remove("country-hover-source");
    overlay = source = null;
    tooltip.hidden = true;
  }
  function codeFor(path) {
    // Choropleth paths expose their location. Small-region markers carry it as customdata.
    return path.__data__.loc || path.__data__.data;
  }
  // Plotly draws its drag surface above the countries. Hit-test the underlying
  // SVG paths, with the enlarged country ahead of its neighbours.
  function countryAt(e) {
    const targets = document.elementsFromPoint(e.clientX, e.clientY);
    if (targets.some(el => el.closest(".modebar"))) return null;
    for (const el of targets) {
      if (el === overlay) return source;
      if (map.contains(el) && el.matches(".choroplethlocation, .scattergeo .point") && codeFor(el)) {
        return el;
      }
    }
    return null;
  }

  function hover(e) {
    if (e.buttons || e.pointerType === "touch") return;
    const path = countryAt(e);
    if (path !== source) {
      clear();
      if (!path) return;
      const matrix = path.getScreenCTM();
      if (!matrix) return;
      const point = path.ownerSVGElement.createSVGPoint();
      point.x = e.clientX;
      point.y = e.clientY;
      const anchor = point.matrixTransform(matrix.inverse());
      source = path;
      overlay = path.cloneNode(false);
      overlay.setAttribute("class", "magnified-country");
      const projected = path.getAttribute("transform") || "";
      overlay.setAttribute("transform",
        `${projected} translate(${anchor.x} ${anchor.y}) scale(1.2) translate(${-anchor.x} ${-anchor.y})`);
      source.classList.add("country-hover-source");
      const layer = path.closest(".choroplethlayer");
      if (layer) layer.after(overlay);
      else path.parentNode.append(overlay);
      const code = codeFor(source);
      const count = regions.counts[code] || 0;
      tooltip.textContent = `${regions.labels[code] || code}\n${count} publication${count === 1 ? "" : "s"}`;
      tooltip.hidden = false;
    }
    if (!source) return;
    const rect = map.getBoundingClientRect();
    tooltip.style.left = Math.max(0, Math.min(e.clientX - rect.left + 12,
      rect.width - tooltip.offsetWidth - 4)) + "px";
    tooltip.style.top = Math.max(0, Math.min(e.clientY - rect.top + 12,
      rect.height - tooltip.offsetHeight - 4)) + "px";
  }

  function press(e) {
    down = e.button === 0 ? {id: e.pointerId, x: e.clientX, y: e.clientY} : null;
  }
  function release(e) {
    const start = down;
    down = null;
    if (!start || e.pointerId !== start.id ||
        Math.hypot(e.clientX - start.x, e.clientY - start.y) > 5) return;
    const path = countryAt(e);
    if (path && window.Shiny) {
      Shiny.setInputValue("affiliation_country", codeFor(path), {priority: "event"});
      clear();
    }
  }
  function cancel() {
    down = null;
    clear();
  }

  map.addEventListener("pointermove", hover, true);
  map.addEventListener("pointerdown", press, true);
  map.addEventListener("pointerup", release, true);
  map.addEventListener("pointercancel", cancel);
  map.addEventListener("pointerleave", cancel);
  map.on("plotly_relayout", clear);
  map.on("plotly_afterplot", clear);
  map.removeCountryHover = function () {
    cancel();
    map.removeEventListener("pointermove", hover, true);
    map.removeEventListener("pointerdown", press, true);
    map.removeEventListener("pointerup", release, true);
    map.removeEventListener("pointercancel", cancel);
    map.removeEventListener("pointerleave", cancel);
    map.removeListener("plotly_relayout", clear);
    map.removeListener("plotly_afterplot", clear);
    style.remove();
    tooltip.remove();
  };
}
