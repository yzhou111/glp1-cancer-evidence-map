function (map) {
  if (map.removeCountryHover) map.removeCountryHover();

  let overlay;
  let source;
  function clear() {
    if (overlay) overlay.remove();
    if (source) source.classList.remove("country-hover-source");
    overlay = null;
    source = null;
  }

  function magnify(event) {
    clear();
    const location = event.points[0].location;
    const paths = map.querySelectorAll(".choroplethlayer .choroplethlocation");
    const country = Array.from(paths).find(path => path.__data__.loc === location);
    if (!country) return;

    // Anchor at the pointer so the part under the mouse stays in place, even for islands.
    const point = country.ownerSVGElement.createSVGPoint();
    const pointer = event.event;
    const matrix = country.getScreenCTM();
    let anchor;
    if (pointer && Number.isFinite(pointer.clientX) && matrix) {
      point.x = pointer.clientX;
      point.y = pointer.clientY;
      anchor = point.matrixTransform(matrix.inverse());
    } else {
      const box = country.getBBox();
      anchor = {x: box.x + box.width / 2, y: box.y + box.height / 2};
    }

    // Copy the country before covering its original footprint, including the basemap land.
    overlay = country.cloneNode(false);
    overlay.setAttribute("class", "magnified-country");
    overlay.style.pointerEvents = "none";
    overlay.setAttribute("transform",
      `translate(${anchor.x} ${anchor.y}) scale(1.2) translate(${-anchor.x} ${-anchor.y})`);
    const background = country.closest(".geo").querySelector(".bg rect");
    map.style.setProperty("--geo-background", getComputedStyle(background).fill);
    source = country;
    source.classList.add("country-hover-source");
    country.closest(".choroplethlayer").after(overlay);
  }

  map.on("plotly_hover", magnify);
  map.on("plotly_unhover", clear);
  map.on("plotly_afterplot", clear);
  map.addEventListener("pointerleave", clear);
  map.addEventListener("pointerdown", clear);
  map.removeCountryHover = function () {
    clear();
    map.removeListener("plotly_hover", magnify);
    map.removeListener("plotly_unhover", clear);
    map.removeListener("plotly_afterplot", clear);
    map.removeEventListener("pointerleave", clear);
    map.removeEventListener("pointerdown", clear);
  };
}
