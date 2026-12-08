(() => {
  "use strict";
  const outputs = new Map();

  function fitDropdown(menu, anchor) {
    const viewport = document.documentElement;
    const margin = 8;
    const bounds = anchor.getBoundingClientRect();
    const width = Math.min(Math.max(bounds.width, 200), viewport.clientWidth - margin * 2);
    const rtl = getComputedStyle(anchor).direction === "rtl";
    const left = Math.max(margin, Math.min(rtl ? bounds.right - width : bounds.left, viewport.clientWidth - margin - width));
    const height = Math.min(216, menu.querySelector(".selectize-dropdown-content")?.scrollHeight + 2 || 216);
    const below = viewport.clientHeight - bounds.bottom - margin;
    const above = bounds.top - margin;
    const placeAbove = below < height && above > below;
    const available = Math.max(0, placeAbove ? above : below);
    menu.style.setProperty("--studio-filter-width", width + "px");
    menu.style.setProperty("--studio-filter-left", left + "px");
    menu.style.setProperty("--studio-filter-top", (placeAbove ? bounds.top - Math.min(height, available) : bounds.bottom) + "px");
    menu.style.setProperty("--studio-filter-height", available + "px");
    menu.classList.add("studio-benchmark-category-positioned");
  }

  window.studioBindBenchmarkFilters = (element, metadata) => {
    const row = element.querySelector(".dataTables_scrollHead thead tr:last-child");
    if (!row || !metadata?.columns?.length) return;
    let state = outputs.get(element.id);
    if (!state || state.run !== metadata.run) {
      state = { run: metadata.run, selected: new Map() };
      outputs.set(element.id, state);
    }
    for (const { field, index, choices } of metadata.columns) {
      const control = row.cells[index]?.querySelector("select")?.selectize;
      if (!control) continue;
      const menu = control.$dropdown?.[0];
      const anchor = control.$control?.[0];
      if (menu && anchor) {
        menu.classList.add("studio-benchmark-category-menu");
        let listeners, frame;
        const scheduleFit = () => {
          cancelAnimationFrame(frame);
          frame = requestAnimationFrame(() => {
            if (control.isOpen && menu.isConnected) fitDropdown(menu, anchor);
          });
        };
        const stopFit = () => {
          listeners?.abort();
          cancelAnimationFrame(frame);
        };
        control.on("dropdown_open", () => {
          stopFit();
          listeners = new AbortController();
          const options = { signal: listeners.signal };
          document.addEventListener("scroll", scheduleFit, { ...options, capture: true });
          window.addEventListener("resize", scheduleFit, options);
          fitDropdown(menu, anchor);
          scheduleFit();
        });
        control.on("dropdown_close", stopFit);
        window.jQuery(element).one("destroy.dt", stopFit);
      }
      const previous = state.selected.get(field);
      if (previous?.size && !control.isDisabled) {
        const labels = new Set(choices.filter(item => previous.has(item.code)).map(item => item.label));
        if (labels.size) control.setValue([...labels]);
      }
      control.on("change", () => {
        const labels = new Set([control.getValue()].flat());
        state.selected.set(field, new Set(choices.filter(item => labels.has(item.label)).map(item => item.code)));
      });
    }
  };
})();
