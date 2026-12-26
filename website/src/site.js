// Navigation, search, copy buttons and links to the repository. Used on every page.
{
  const $ = (s, e = document) => e.querySelector(s), all = (s, e = document) => [...e.querySelectorAll(s)], root = document.documentElement.dataset.root || "";

  // On GitHub Pages the address of the site gives the address of the repository.
  // Another address can be set in website/build.R.
  const host = location.hostname, part = location.pathname.split("/")[1];
  const repository = document.documentElement.dataset.repository ||
    (host.endsWith(".github.io") ? "https://github.com/" + host.split(".")[0] + "/" + (part && !part.endsWith(".html") ? part : host) : "");
  if (repository) {
    const short = repository.replace(/^https:\/\/github.com\//, "").replace(/\/$/, "");
    for (const a of all("[data-repo]")) { a.href = repository.replace(/\/$/, "") + a.dataset.repo; a.hidden = false; }
    for (const e of all("[data-online]")) e.hidden = false;
    for (const e of all("[data-local]")) e.hidden = true;
    for (const e of all("[data-owner]")) e.textContent = short;
  }

  const nav = $(".top nav"), menu = $(".menu");
  menu.addEventListener("click", () => menu.setAttribute("aria-expanded", nav.classList.toggle("open")));

  document.addEventListener("click", async (e) => {
    const b = e.target.closest(".copy");
    if (!b) return;
    const text = [...b.parentElement.querySelectorAll("pre")].filter((p) => !p.closest("[hidden]")).map((p) => p.innerText.trimEnd()).join("\n");
    try { await navigator.clipboard.writeText(text); b.textContent = "Copied"; } catch (err) {
      const r = document.createRange(); r.selectNodeContents(b.parentElement.querySelector("pre")); getSelection().removeAllRanges(); getSelection().addRange(r); b.textContent = "Selected";
    }
    setTimeout(() => { b.textContent = "Copy"; }, 1600);
  });

  // Search
  const box = $("dialog"), input = $("input", box), list = $("ul", box), none = $("p", box);
  let hits = [], on = 0;
  const show = () => {
    const words = input.value.toLowerCase().split(/\s+/).filter(Boolean);
    const score = (d) => { const name = d.t.toLowerCase(), rest = (d.d + " " + (d.k || "")).toLowerCase(); let n = 0; for (const w of words) { if (name.startsWith(w)) n += 12; else if (name.includes(w)) n += 8; else if (rest.includes(w)) n += 3; else return 0; } return n; };
    hits = words.length ? (window.INDEX || []).map((d) => [score(d), d]).filter((x) => x[0]).sort((a, b) => b[0] - a[0]).slice(0, 12).map((x) => x[1]) : (window.INDEX || []).filter((d) => d.first);
    on = 0; list.replaceChildren(...hits.map((d, i) => { const li = document.createElement("li"), a = document.createElement("a"), b = document.createElement("b"), s = document.createElement("span"); a.href = root + d.u; b.textContent = d.t; s.textContent = d.d; a.append(b, s); if (!i) a.className = "on"; li.append(a); return li; }));
    none.hidden = hits.length > 0;
  };
  const open = () => { if (box.open) return; box.showModal(); input.value = ""; show(); input.focus(); };
  $(".find").addEventListener("click", open); input.addEventListener("input", show);
  box.addEventListener("click", (e) => { if (e.target === box) box.close(); });
  list.addEventListener("click", () => box.close());
  input.addEventListener("keydown", (e) => {
    const a = all("a", list);
    if (e.key === "Enter" && a[on]) { e.preventDefault(); a[on].click(); }
    if (e.key !== "ArrowDown" && e.key !== "ArrowUp") return;
    e.preventDefault(); a[on]?.classList.remove("on"); on = (on + (e.key === "ArrowDown" ? 1 : a.length - 1)) % a.length; a[on]?.classList.add("on"); a[on]?.scrollIntoView({ block: "nearest" });
  });
  addEventListener("keydown", (e) => { if ((e.key === "k" && (e.metaKey || e.ctrlKey)) || (e.key === "/" && !/INPUT|TEXTAREA|SELECT/.test(e.target.tagName))) { e.preventDefault(); open(); } });

  // Show the current entry of a long list.
  { const box = $(".side"), a = $(".side a[aria-current]"); if (box && a && box.scrollHeight > box.clientHeight) box.scrollTop = a.offsetTop - box.clientHeight / 2; if (box && innerWidth < 961) box.querySelector("details").open = false; }

  // Mark the part of a long page that is in view.
  const side = all(".side a[href^='#']");
  if (side.length) {
    const heads = side.map((a) => document.getElementById(decodeURIComponent(a.hash.slice(1))));
    const mark = () => { let k = 0; heads.forEach((h, i) => { if (h && h.getBoundingClientRect().top < 130) k = i; }); side.forEach((a, i) => i === k ? a.setAttribute("aria-current", "true") : a.removeAttribute("aria-current")); };
    addEventListener("scroll", mark, { passive: true }); mark();
  }
}
