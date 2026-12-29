(() => {
  "use strict";

  function find(hash) {
    const id = hash.slice(1);
    try {
      return document.getElementById(id) ?? document.getElementById(decodeURIComponent(id));
    } catch {
      return null;
    }
  }

  function followReader() {
    document.querySelector(".pages [aria-current]")?.scrollIntoView({ block: "nearest" });
    const toc = document.querySelector("nav.side .toc");
    if (!toc) return;
    const entries = [];
    for (const link of toc.querySelectorAll("a")) {
      const start = find(link.hash);
      if (start) entries.push({ link, start });
    }
    let shown = "";
    let waiting = false;

    function sectionsInView() {
      const top = document.querySelector("header").getBoundingClientRect().bottom + 16;
      const tops = entries.map(({ start }) => start.getBoundingClientRect().top);
      tops.push(document.querySelector("main").getBoundingClientRect().bottom);
      return entries.filter((_, i) => tops[i] < innerHeight && top < tops[i + 1]);
    }

    function mark(inView) {
      for (const { link } of entries) link.classList.remove("here", "around");
      for (const { link } of inView) {
        link.classList.add("here");
        let item = link.parentElement.parentElement.closest("li");
        for (; item; item = item.parentElement.closest("li")) item.querySelector("a").classList.add("around");
      }
    }

    function keepInView(inView) {
      const box = toc.getBoundingClientRect();
      const first = inView[0].link.getBoundingClientRect();
      const last = inView[inView.length - 1].link.getBoundingClientRect();
      if (first.top < box.top) toc.scrollTop += first.top - box.top;
      else if (box.bottom < last.bottom) toc.scrollTop += Math.min(last.bottom - box.bottom, first.top - box.top);
    }

    function update() {
      waiting = false;
      const inView = sectionsInView();
      const now = inView.map(({ link }) => link.hash).join();
      if (now === shown) return;
      shown = now;
      mark(inView);
      if (inView.length) keepInView(inView);
    }

    function later() {
      if (!waiting) requestAnimationFrame(update);
      waiting = true;
    }

    addEventListener("scroll", later, { passive: true });
    addEventListener("resize", later);
    const observer = new ResizeObserver(() => {
      shown = "";
      later();
    });
    observer.observe(document.querySelector("main"));
    observer.observe(toc);
    update();
  }

  function addMenu() {
    const lists = document.getElementById("lists");
    const button = document.createElement("button");
    button.type = "button";
    button.className = "menu";
    button.textContent = "\u2630";
    button.setAttribute("aria-label", "Contents");
    document.querySelector("header .menu").replaceWith(button);
    const show = (open) => {
      lists.classList.toggle("open", open);
      button.setAttribute("aria-expanded", open);
    };
    show(false);

    document.addEventListener("click", ({ target }) => {
      if (button.contains(target)) show(!lists.classList.contains("open"));
      else if (!lists.contains(target) || target.closest("a")) show(false);
    });
    document.addEventListener("keydown", ({ key }) => {
      if (key !== "Escape" || !lists.classList.contains("open")) return;
      show(false);
      button.focus();
    });
  }

  function showTargets() {
    function activate(target) {
      for (const old of document.querySelectorAll(".active")) old.classList.remove("active");
      if (!target) return;
      for (let el = target.closest("details"); el; el = el.parentElement.closest("details")) el.open = true;
      target.classList.add("active");
    }

    function reveal(target) {
      activate(target);
      const { top, bottom } = target.getBoundingClientRect();
      const bar = document.querySelector("header").getBoundingClientRect().bottom;
      if (bottom <= bar || innerHeight <= top) target.scrollIntoView();
      if (target.tabIndex < 0) target.tabIndex = -1;
      target.focus({ preventScroll: true });
    }

    document.addEventListener("click", (event) => {
      if (event.defaultPrevented || event.ctrlKey || event.metaKey || event.shiftKey || event.altKey) return;
      const link = event.target.closest("a[href^='#']");
      const target = link && find(link.hash);
      if (!target) return;
      event.preventDefault();
      if (link.hash === location.hash) {
        target.classList.toggle("active");
        return;
      }
      history.pushState(null, "", link.hash);
      reveal(target);
    });
    addEventListener("popstate", () => activate(find(location.hash)));
    const target = find(location.hash);
    if (target) reveal(target);
  }

  document.documentElement.classList.add("live");
  followReader();
  addMenu();
  showTargets();
})();
