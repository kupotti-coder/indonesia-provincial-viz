(() => {
  let arrow;
  let label;

  function clearArrow() {
    if (arrow) arrow.remove();
    if (label) label.remove();
    arrow = null;
    label = null;
  }

  function showArrow(event) {
    const mark = event.target.closest("#province_map svg [data-id]");
    if (!mark) return;
    const widget = mark.closest("#province_map");
    const province = mark.getAttribute("data-id");
    // The scatterplot is the right-hand panel. Locate its mark even when
    // the graphics device emits a path or a group instead of a circle.
    const matches = Array.from(widget.querySelectorAll("svg [data-id]"))
      .filter(node => node.getAttribute("data-id") === province);
    const point = matches.reduce((right, node) =>
      node.getBoundingClientRect().left > right.getBoundingClientRect().left ? node : right, mark);
    const svg = point.ownerSVGElement;
    clearArrow();
    const box = point.getBBox();
    const x = box.x + box.width / 2;
    const y = box.y + box.height / 2;
    arrow = document.createElementNS(svg.namespaceURI, "g");
    const path = document.createElementNS(svg.namespaceURI, "path");
    // Tip at the point centre; the tail is 1.7 point diameters away.
    path.setAttribute("d", "M 0 0 L 0.76 -0.32 L 0.61 -0.47 L 1.27 -1.13 L 1.13 -1.27 L 0.47 -0.61 L 0.32 -0.76 Z");
    const relative = svg.getScreenCTM().inverse().multiply(point.getScreenCTM());
    const { a, b, c, d, e, f } = relative;
    path.setAttribute("transform",
      `matrix(${a} ${b} ${c} ${d} ${e} ${f}) translate(${x} ${y}) scale(${box.width})`);
    path.setAttribute("fill", "#d71920");
    arrow.setAttribute("pointer-events", "none");
    arrow.setAttribute("aria-hidden", "true");
    arrow.appendChild(path);
    svg.appendChild(arrow);

    // Position the HTML label in screen coordinates alongside the arrow tail.
    // This keeps text outside the plot's SVG styles and clipping regions.
    const rect = point.getBoundingClientRect();
    const tailX = rect.left + rect.width * 1.7;
    const tailY = rect.top + rect.height / 2 - rect.width * 1.2;
    label = document.createElement("span");
    label.textContent = province;
    label.style.cssText = "position:fixed;z-index:2147483647;pointer-events:none;" +
      "white-space:nowrap;color:#202020;background:white;padding:1px 4px;" +
      "border-radius:3px;font:600 13px/1.3 sans-serif;";
    document.body.appendChild(label);
    const size = label.getBoundingClientRect();
    const right = Math.min(window.innerWidth, widget.getBoundingClientRect().right);
    const left = tailX + 3 + size.width <= right ? tailX + 3 : tailX - size.width - 3;
    label.style.left = Math.max(0, left) + "px";
    label.style.top = Math.max(0, tailY - size.height) + "px";
  }

  window.addEventListener("scroll", clearArrow, true);
  window.addEventListener("resize", clearArrow);
  document.addEventListener("pointerover", showArrow, true);
  document.addEventListener("pointerout", event => {
    if (event.target.closest("#province_map svg [data-id]")) clearArrow();
  });
})();
