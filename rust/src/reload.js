function show(problem) {
  let box = document.getElementById("ldoc-problem");
  if (!box) {
    box = document.createElement("pre");
    box.id = "ldoc-problem";
    box.style.cssText = "position: fixed; inset: auto 0 0 0; z-index: 9; margin: 0; padding: 1rem; " +
      "max-height: 60vh; overflow: auto; background: #300; color: #fdd; border-top: 3px solid #e44; " +
      "font: 14px/1.4 monospace; white-space: pre-wrap;";
    document.body.append(box);
  }
  box.textContent = problem;
  box.hidden = problem === "";
}

async function ask() {
  try {
    const page = encodeURIComponent(location.pathname);
    const answer = await fetch(`/.ldoc/changes?after=${seen}&page=${page}`);
    const { number, reload, problem } = await answer.json();
    if (reload) return location.reload();
    seen = number;
    show(problem);
  } catch {}
  setTimeout(ask, document.hidden ? 2000 : 250);
}
ask();
