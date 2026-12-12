"""(^ticket(1028)) The page style of the Hazel reports series (matthewhammer.org/hazel/reports), carried here so that
tools/report92 renders with no other checkout: the series' base CSS, the charts' extras and hover bubble, and the code
page's listing layout."""
BASE = """  :root {
    --bg: #fbfaf7; --paper: #ffffff; --ink: #1f2328; --muted: #5b6470; --line: #e3e0d8;
    --accent: #6d28d9; --good: #15803d; --warn: #b45309; --bad: #b91c1c; --link: #1d4ed8; --accent2: #0e7490; --cx: #d6d1c6;
  }
  @media (prefers-color-scheme: dark) {
    :root:not([data-theme="light"]) {
      --bg: #15171a; --paper: #1d2024; --ink: #e8e6e3; --muted: #a2a9b3; --line: #33373d;
      --accent: #c4b5fd; --good: #4ade80; --warn: #fbbf24; --bad: #f87171; --link: #93c5fd; --accent2: #67e8f9; --cx: #5d636b;
    }
  }
  :root[data-theme="dark"] { --bg: #15171a; --paper: #1d2024; --ink: #e8e6e3; --muted: #a2a9b3; --line: #33373d;
    --accent: #c4b5fd; --good: #4ade80; --warn: #fbbf24; --bad: #f87171; --link: #93c5fd; --accent2: #67e8f9; --cx: #5d636b; }
  * { box-sizing: border-box; }
  body { margin: 0; background: var(--bg); color: var(--ink);
         font: 16px/1.55 system-ui, "Segoe UI", Roboto, sans-serif; }
  main { max-width: 1020px; margin: 0 auto; padding: 32px 16px 80px; }
  h1 { font-size: 2em; line-height: 1.2; margin: 0 0 6px; }
  h2 { font-size: 1.35em; margin: 48px 0 10px; padding-top: 8px; border-top: 2px solid var(--line); }
  h3 { font-size: 1.05em; margin: 26px 0 6px; }
  p, li { max-width: 76ch; }
  .sub { color: var(--muted); margin: 0 0 24px; }
  .series { color: var(--muted); margin: 0 0 6px; font-size: 0.92em; }
  .headline { background: var(--paper); border-left: 4px solid var(--accent); padding: 10px 14px; border-radius: 6px; }
  .headline > p { margin: 6px 0; }
  ol.ans { padding-left: 1.4em; margin: 8px 0; }
  ol.ans > li { max-width: none; margin: 14px 0; }
  ol.ans > li > .row { display: grid; grid-template-columns: minmax(0, 1fr) 300px; gap: 16px; align-items: center; }
  ol.ans > li p { margin: 0; }
  figure.mini { margin: 0; background: var(--bg); border: 1px solid var(--line); border-radius: 10px; padding: 8px 10px; }
  figure.mini figcaption { font-size: 0.8em; margin-top: 4px; }
  @media (max-width: 760px) { ol.ans > li > .row { grid-template-columns: minmax(0, 1fr); } figure.mini { max-width: 340px; } }
  a { color: var(--link); text-decoration: underline; text-underline-offset: 2px; }
  a code { color: var(--link); }
  a.cl { text-decoration: none; } a.cl:hover code { text-decoration: underline; }
  sup.at { font-size: 0.68em; color: var(--muted); margin-left: 2px; font-weight: 600; }
  .good { color: var(--good); } .warn { color: var(--warn); } .bad { color: var(--bad); }
  figure.fig { background: var(--paper); border: 1px solid var(--line); border-radius: 12px; padding: 12px 14px; margin: 18px 0; }
  .figscroll { overflow-x: auto; -webkit-overflow-scrolling: touch; }
  figcaption { color: var(--muted); font-size: 0.9em; margin-top: 6px; max-width: 80ch; }
  table { border-collapse: collapse; width: 100%; font-size: 0.92em; }
  th, td { text-align: left; padding: 7px 8px; border-bottom: 1px solid var(--line); vertical-align: top; }
  th { color: var(--muted); font-weight: 600; }
  td.n { font-variant-numeric: tabular-nums; white-space: nowrap; }
  .scroll { overflow-x: auto; }
  code { font-size: 0.9em; background: color-mix(in srgb, var(--line) 50%, transparent); padding: 0 4px; border-radius: 4px; overflow-wrap: anywhere; }
  pre.code { background: var(--paper); border: 1px solid var(--line); border-radius: 8px; padding: 10px 12px; overflow-x: auto;
             font: 13px/1.45 ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; margin: 6px 0 4px; }
  pre.code .rm { color: var(--bad); } pre.code .ad { color: var(--good); } pre.code .cm { color: var(--muted); }
  .codepair { display: grid; grid-template-columns: minmax(0, 1fr) minmax(0, 1fr); gap: 14px; }
  @media (max-width: 760px) { .codepair { grid-template-columns: minmax(0, 1fr); } }
  .codepair h4 { margin: 6px 0 0; font-size: 0.95em; }
  .note { color: var(--muted); font-size: 0.9em; }
  .callout { background: var(--paper); border: 1px solid var(--line); border-left: 4px solid var(--accent2); border-radius: 6px; padding: 8px 14px; margin: 14px 0; }
  .callout.warn { border-left-color: var(--warn); }
  section.q { background: var(--paper); border: 1px solid var(--line); border-left: 4px solid var(--accent); border-radius: 8px; padding: 6px 16px 10px; margin: 20px 0; }
  section.q h3 { margin: 10px 0 6px; line-height: 1.4; }
  section.q h3 .qn { color: var(--accent); margin-right: 6px; }
  .tags { margin: 2px 0 8px; }
  .tag { display: inline-block; font-size: 0.78em; font-weight: 600; padding: 1px 9px; border-radius: 999px; margin: 0 6px 4px 0; border: 1px solid; }
  .tag.ans { color: var(--good); border-color: var(--good); background: color-mix(in srgb, var(--good) 10%, transparent); }
  .tag.now { color: var(--accent2); border-color: var(--accent2); background: color-mix(in srgb, var(--accent2) 10%, transparent); }
  .tag.cyrus { color: var(--accent); border-color: var(--accent); background: color-mix(in srgb, var(--accent) 10%, transparent); }
  .tag.block { color: var(--warn); border-color: var(--warn); background: color-mix(in srgb, var(--warn) 12%, transparent); }
  .tag.open { color: var(--muted); border-color: var(--line); }
  .answer { background: color-mix(in srgb, var(--good) 9%, var(--paper)); border: 1px solid color-mix(in srgb, var(--good) 45%, var(--line)); border-radius: 6px; padding: 8px 12px; margin: 8px 0; max-width: 80ch; }
  .after { max-width: 80ch; }
  ul.ev { padding-left: 1.2em; } ul.ev li { margin: 5px 0; max-width: 84ch; }
  ul.ev .refs { color: var(--muted); font-size: 0.92em; }
  ol.opts li { margin: 6px 0; max-width: 82ch; }
  .optnote { display: inline-block; font-size: 0.8em; font-weight: 600; color: var(--accent); margin-left: 4px; }
  .optnote.out { color: var(--muted); text-decoration: line-through; text-decoration-thickness: 1px; }
  button.copylink { margin-left: 8px; font: 600 12px system-ui, sans-serif; padding: 1px 8px; border: 1px solid var(--line);
    border-radius: 999px; background: var(--bg); color: var(--muted); cursor: pointer; vertical-align: 2px; }
  button.copylink:hover { color: var(--ink); border-color: var(--muted); }
  button.copylink.done { color: var(--good); border-color: var(--good); }
  input.copyfield { display: block; width: 100%; max-width: 640px; margin: 4px 0; font: 13px ui-monospace, monospace;
    background: var(--paper); color: var(--ink); border: 1px solid var(--line); border-radius: 4px; padding: 3px 6px; }
  .cyrus { background: var(--paper); border: 1px solid var(--line); border-left: 4px solid var(--accent); border-radius: 8px; padding: 4px 16px; }
  .cyrus li { margin: 8px 0; }
  details.ev summary { cursor: pointer; color: var(--link); }
  .wip { color: var(--warn); font-weight: 600; }

svg.fig { width: 100%; height: auto; max-width: 900px; display: block; margin: 0 auto; }
svg.fig text { font: 13px system-ui, sans-serif; fill: var(--ink); }
svg.fig .mono { font: 12.5px ui-monospace, monospace; }
svg.fig .small { font-size: 11px; fill: var(--muted); }
svg.fig .box { fill: var(--paper); stroke: var(--line); stroke-width: 1.5; }
svg.fig .hz { fill: color-mix(in srgb, var(--accent) 14%, var(--paper)); stroke: var(--accent); stroke-width: 1.5; }
svg.fig .game { fill: color-mix(in srgb, var(--warn) 14%, var(--paper)); stroke: var(--warn); stroke-width: 1.5; }
svg.fig .snap { fill: color-mix(in srgb, var(--accent2) 16%, var(--paper)); stroke: var(--accent2); stroke-width: 1.2; }
svg.fig .arrow { stroke: var(--muted); stroke-width: 1.6; fill: none; marker-end: url(#ah); }
svg.fig .ahead { fill: var(--muted); }
svg.fig .on { fill: var(--accent); } svg.fig .off { fill: var(--line); }
svg.fig .kindtxt { font-size: 10.5px; }
figure { margin: 1.6em 0; } figcaption { color: var(--muted); font-size: 0.9em; max-width: 52em; margin: 0.5em auto 0; }
pre.hz, pre.fu { background: #000; color: #f8f8f2; border-radius: 8px; padding: 10px 12px; overflow: auto; font-size: 0.86em; line-height: 1.5; }
pre.wrap { white-space: pre-wrap; overflow-wrap: anywhere; }
pre.hz .hk { color: #5fd7ff; font-weight: 700; } pre.hz .hC { color: #ff87ff; } pre.hz .hv { color: #f8f8f2; } pre.hz .hs { color: #ffb86c; }
pre.hz .hn { color: #bd93f9; } pre.hz .hc { color: #87ff87; font-style: italic; } pre.hz .ho { color: #ffd75f; }
pre.fu .fk { color: #569CD6; } pre.fu .fT { color: #a989d0; } pre.fu .fv { color: #f6ead2; } pre.fu .fs { color: #c87e60; } pre.fu .fc { color: #6A9955; }
pre.fu .fy { color: #d3a8de; font-weight: 600; } pre.fu .ft { color: #e5c07b; }
p.part { font: 700 1.5em system-ui, sans-serif; margin: 2.2em 0 0.1em; padding-top: 0.6em; border-top: 3px solid var(--accent); }
p.part span { color: var(--accent); margin-right: 0.4em; } p.partsub { color: var(--muted); margin: 0 0 1em; font-style: italic; }
nav.outline { border: 1px solid var(--line); border-radius: 10px; padding: 8px 18px; margin: 1em 0; background: var(--paper); }
nav.outline ol.parts > li { margin: 0.35em 0; } nav.outline ol ol { margin: 0.1em 0 0.3em; font-size: 0.93em; } p.intro { font-size: 1.05em; }
code.hzi { background: #000; color: #f8f8f2; padding: 1px 6px; border-radius: 5px; font-size: 0.88em; }
code.hzi .hk { color: #5fd7ff; font-weight: 700; } code.hzi .hC { color: #ff87ff; } code.hzi .hv { color: #f8f8f2; } code.hzi .hs { color: #ffb86c; }
code.hzi .hn { color: #bd93f9; } code.hzi .ho { color: #ffd75f; }
.codecap { color: var(--muted); font-size: 0.85em; margin: 0.6em 0 0.2em; }
a.src code { font-size: 0.85em; }
table.t { border-collapse: collapse; font-size: 0.9em; } table.t td, table.t th { border-bottom: 1px solid var(--line); padding: 4px 8px; text-align: left; vertical-align: top; }
.addr { font: 0.86em ui-monospace, monospace; }
details[data-pic] { border-bottom: 1px solid var(--line); padding: 2px 0; }
details[data-pic] summary { cursor: pointer; list-style: none; display: flex; gap: 10px; align-items: baseline; }
details[data-pic] summary::-webkit-details-marker { display: none; }
details[data-pic] summary .addr { color: var(--accent); }
details[data-pic] summary .what { color: var(--muted); font-size: 0.85em; }
details[data-pic] .pic { margin: 6px 0 14px; } details[data-pic] .pic .main { display: flex; flex-wrap: wrap; gap: 12px; align-items: flex-end; }
details[data-pic] .gallery { display: grid; grid-template-columns: repeat(auto-fill, minmax(150px, 1fr)); gap: 8px; }
details[data-pic] .gallery figure.small img { width: 100%; max-height: none; } details[data-pic] .gallery figcaption { font-size: 0.72em; line-height: 1.25; }
button.copylink { margin-left: auto; font-size: 0.75em; padding: 1px 8px; border-radius: 999px; border: 1px solid var(--line); background: var(--paper); color: var(--muted); cursor: pointer; } details[data-pic] .pic figure { margin: 0; } details[data-pic] .pic figcaption { margin: 2px 0 0; font-size: 0.8em; } details[data-pic] .pic img { max-height: 280px; max-width: min(100%, 560px); border: 1px solid var(--line); border-radius: 6px; background: #fff; }
h3.grp { margin-top: 1.2em; }

  table.ideas td:first-child { font-weight: 600; white-space: nowrap; }
  .meas { color: var(--good); font-weight: 600; } .est { color: var(--warn); font-weight: 600; }
"""
EXTRA = """
  pre.code { overflow-x: auto; font-size: 0.82em; }
  .wrap { overflow-x: auto; max-width: 100%; }   /* (a wide table scrolls in its box, not the page, on a phone) */
  .viz { --s1: #2a78d6; --s2: #eb6834; --s3: #1baf7a; --s4: #eda100; --s5: #9b59d0; --s6: #d1457f; --s7: #6b7f2a; --s8: #5f6b7a; }
  @media (prefers-color-scheme: dark) { :root:not([data-theme="light"]) .viz { --s1: #3987e5; --s2: #d95926; --s3: #199e70; --s4: #c98500; --s5: #a66ee0; --s6: #e0659a; --s7: #93a845; --s8: #8b97a6; } }
  :root[data-theme="dark"] .viz { --s1: #3987e5; --s2: #d95926; --s3: #199e70; --s4: #c98500; --s5: #a66ee0; --s6: #e0659a; --s7: #93a845; --s8: #8b97a6; }
  .viz .grid { stroke: var(--line); stroke-width: 1; }
  .viz text { fill: var(--muted); font-size: 11px; }
  .viz text.lbl { fill: var(--ink); }
  .viz { cursor: crosshair; }
  .tcap { margin: 1.2em 0 0.3em; font-size: 0.92em; }
  .main-idea { border-left: 4px solid var(--accent, #2563eb); padding: 0.4em 0 0.4em 0.9em; margin: 1.2em 0 0.6em; }
  ul.findings { margin-top: 0.3em; } ul.findings li { margin: 0.25em 0; }
  tr.edge td { color: var(--muted); font-style: italic; }
  .bubble { position: fixed; z-index: 50; pointer-events: none; background: var(--paper); color: var(--ink); border: 1px solid var(--line);
            border-radius: 6px; padding: 8px 12px; font: inherit; font-size: 1rem; line-height: 1.45; box-shadow: 0 2px 10px rgba(0,0,0,0.18); }
  .bubble .sw { display: inline-block; width: 0.75em; height: 0.75em; border-radius: 50%; margin-right: 6px; vertical-align: -1px; }
  .bubble .k { color: var(--muted); }
"""
# (Matthew, 2026-12-07: "for figure 8, and all future plots, I want to hover over the line and get the data in a bubble (labeled numbers,
# with vert and horz labels in the bubble along with the two numbers)"): the nearest point within 40 px of the pointer, in any chart
BUBBLE = """<script>(function () {
  var b = document.createElement("div"); b.className = "bubble"; b.hidden = true; document.body.appendChild(b);
  function near(svg, e) { var best = null, bd = 40 * 40;
    svg.querySelectorAll("circle[data-y]").forEach(function (c) { var r = c.getBoundingClientRect(), dx = r.left + r.width / 2 - e.clientX, dy = r.top + r.height / 2 - e.clientY, d = dx * dx + dy * dy;
      if (d < bd) { bd = d; best = c; } }); return best; }
  document.querySelectorAll("svg.viz").forEach(function (svg) {
    svg.addEventListener("mousemove", function (e) { var c = near(svg, e); if (!c) { b.hidden = true; return; }
      var d = c.dataset, cs = getComputedStyle(c).fill;
      b.innerHTML = '<div><span class="sw" style="background:' + cs + '"></span><b></b></div><div><span class="k"></span>: <span></span></div><div><span class="k"></span>: <span></span></div>';
      var f = b.querySelectorAll("b, span:not(.sw)"); f[0].textContent = d.s; f[1].textContent = d.xl; f[2].textContent = d.x; f[3].textContent = d.yl; f[4].textContent = d.y;
      b.hidden = false; var x = e.clientX + 14, y = e.clientY + 14, w = b.offsetWidth, h = b.offsetHeight;
      b.style.left = Math.min(x, innerWidth - w - 8) + "px"; b.style.top = (y + h > innerHeight ? e.clientY - h - 10 : y) + "px"; });
    svg.addEventListener("mouseleave", function () { b.hidden = true; });
  });
})();</script>"""


PAGE_CSS = """
  .listing { margin: 1.6em 0; }
  .listing .lt { margin: 0 0 0.4em; }
  .seg { display: grid; grid-template-columns: minmax(0, 1fr) 17rem; gap: 0 1rem; border-left: 4px solid transparent; padding-left: 8px; }
  .seg pre.code { margin: 0; padding: 2px 0; white-space: pre; }
  .seg aside { font-size: 0.86em; color: var(--ink); padding: 2px 0 8px; border-top: 1px solid var(--line); }
  .seg aside:empty { border-top: none; }
  .seg.same { border-left-color: #8a96a3; } .seg.new { border-left-color: #1baf7a; } .seg.changed { border-left-color: #eda100; } .seg.timed { border-left-color: #2a78d6; }
  .chip { display: inline-block; font-size: 0.85em; padding: 0 6px; border-radius: 9px; border: 1px solid var(--line); }
  .chip.same { border-color: #8a96a3; } .chip.new { border-color: #1baf7a; } .chip.changed { border-color: #eda100; } .chip.timed { border-color: #2a78d6; }
  a.ln { font-variant-numeric: tabular-nums; color: var(--muted); }
  .legend span { margin-right: 0.8em; }
  @media (max-width: 860px) { .seg { grid-template-columns: minmax(0, 1fr); } .seg aside { border-top: none; padding-bottom: 10px; } }
"""
