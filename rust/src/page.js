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
      const end = (i) => tops.slice(i + 1).find((next) => tops[i] < next) ?? tops[i];
      return entries.filter((_, i) => tops[i] < innerHeight && top < end(i));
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

  function makeRoom() {
    const root = document.documentElement;
    const main = document.querySelector("main");
    const toc = document.querySelector("nav.side .toc");
    if (!toc) return;
    const chunks = document.querySelectorAll("main > .chunk");
    const wide = matchMedia("(min-width: 72rem) and (min-aspect-ratio: 1/1)");
    let height = 0;
    let shown = Infinity;
    let waiting = false;
    let timer = 0;

    function roomForList() {
      const start = toc.getBoundingClientRect().top;
      if (!root.classList.contains("tucked")) height = toc.scrollHeight;
      const end = Math.min(start + height, innerHeight);
      const top = document.querySelector("header").getBoundingClientRect().bottom;
      const right = main.getBoundingClientRect().right;
      const isBeside = (box) => right < box.right && box.top < end && top < box.bottom;
      const lines = [...chunks]
        .filter((chunk) => isBeside(chunk.getBoundingClientRect()))
        .flatMap(linesOf)
        .filter(isBeside);
      return Math.min(...lines.map((line) => line.top - start));
    }

    function linesOf(chunk) {
      const parts = chunk.querySelectorAll(":scope > .caption, :is(.head, summary) > :not(.language), pre");
      return [...parts].flatMap((part) => {
        const range = document.createRange();
        range.selectNodeContents(part);
        return [...range.getClientRects()];
      });
    }

    function show(room) {
      const least = Math.min(height, 10 * parseFloat(getComputedStyle(root).fontSize));
      shown = room;
      root.classList.toggle("tucked", room < least);
      root.classList.toggle("short", least <= room && room < height);
      toc.style.setProperty("--room", `${room}px`);
    }

    function update() {
      waiting = false;
      clearTimeout(timer);
      const room = wide.matches ? roomForList() : Infinity;
      if (room < shown) show(room);
      else if (shown < room) timer = setTimeout(show, wide.matches ? 500 : 0, room);
    }

    function later() {
      if (!waiting) requestAnimationFrame(update);
      waiting = true;
    }

    toc.addEventListener("click", (event) => {
      if (!matchMedia("(hover: none)").matches || !root.classList.contains("tucked")) return;
      if (toc.classList.contains("open")) return;
      event.preventDefault();
      event.stopPropagation();
      toc.classList.add("open");
    }, true);
    document.addEventListener("click", ({ target }) => {
      if (!toc.contains(target) || target.closest("a")) toc.classList.remove("open");
    });

    addEventListener("scroll", later, { passive: true });
    addEventListener("resize", later);
    new ResizeObserver(later).observe(main);
    update();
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

  function addBacklinks() {
    const places = new Map();
    const add = (hash, link) => {
      const target = find(hash);
      if (target) places.set(target, [...(places.get(target) ?? []), link]);
    };
    let section = "";
    for (const el of document.querySelectorAll("main :is(h1, h2, h3, h4, h5, h6, a[id^='linkNumber-'])")) {
      if (el.localName !== "a") section = [...el.childNodes].map((part) => part.textContent).join(" ");
      else if (el.getAttribute("href").startsWith("#")) add(el.hash, { href: `#${el.id}`, text: section });
    }
    for (const group of document.querySelectorAll("#links-here details")) {
      const title = group.querySelector("summary").textContent;
      for (const item of group.querySelectorAll("li")) {
        const [to, from] = item.querySelectorAll("a");
        add(to.hash, { href: from.getAttribute("href"), text: `${title}: ${from.textContent}` });
      }
    }

    function place(target, button) {
      if (target.matches(".line-label")) target.after(button);
      else if (target.matches(".chunk")) {
        const head = target.querySelector(".head, summary");
        head.insertBefore(button, head.querySelector(".used-by, .language"));
      } else if (target.matches("figure, table")) target.querySelector(".caption").append(button);
      else if (target.matches("h1, h2, h3, h4, h5, h6, dt")) target.append(button);
    }

    const popup = document.createElement("div");
    popup.className = "popup";
    popup.hidden = true;
    document.body.append(popup);
    let opener = null;

    function close() {
      popup.hidden = true;
      opener?.setAttribute("aria-expanded", "false");
      opener = null;
    }

    function open(button, links, byKeyboard) {
      const list = document.createElement("ul");
      for (const { href, text } of links) {
        const item = document.createElement("li");
        const link = document.createElement("a");
        link.href = href;
        link.textContent = text;
        item.append(link);
        list.append(item);
      }
      popup.replaceChildren(list);
      popup.hidden = false;
      opener = button;
      button.setAttribute("aria-expanded", "true");
      const { left, bottom } = button.getBoundingClientRect();
      popup.style.left = `${Math.max(0, Math.min(left, innerWidth - popup.offsetWidth - 10))}px`;
      popup.style.top = `${Math.max(0, Math.min(bottom + 4, innerHeight - popup.offsetHeight - 10))}px`;
      if (byKeyboard) list.querySelector("a").focus({ preventScroll: true });
    }

    for (const [target, links] of places) {
      const button = document.createElement("button");
      button.type = "button";
      button.className = "backlinks";
      button.textContent = `\u2190${links.length}`;
      button.setAttribute("aria-label", "Links to this");
      button.setAttribute("aria-expanded", "false");
      button.addEventListener("click", (event) => {
        const again = opener === button;
        close();
        if (!again) open(button, links, event.detail === 0);
      });
      place(target, button);
    }

    document.addEventListener("click", ({ target }) => {
      if (!opener?.contains(target) && (!popup.contains(target) || target.closest("a"))) close();
    });
    document.addEventListener("keydown", ({ key }) => {
      if (key !== "Escape" || !opener) return;
      opener.focus({ preventScroll: true });
      close();
    });
    addEventListener("scroll", close, { passive: true });
  }

  document.documentElement.classList.add("live");
  followReader();
  addMenu();
  makeRoom();
  showTargets();
  addBacklinks();
})();
