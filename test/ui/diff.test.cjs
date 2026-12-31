const assert = require("node:assert/strict");
const test = require("node:test");
const loadUi = require("./load-ui.cjs");

function page() {
  const files = [
    { file: "/src/a.abap", extension: "abap", "object-type": "CLAS", "changed-by": "ME" },
    { file: "/src/b.abap", extension: "abap", "object-type": "PROG", "changed-by": "OTHER" },
    { file: "/src/a.abap.xml", extension: "xml", "object-type": "CLAS", "changed-by": "ME" }
  ];
  const rows = files.map(attrs => ({ className: "diff", style: { display: "" },
    getAttribute(name) { return attrs[name.slice(5)]; } }));
  const jumps = files.map(file => ({ text: file.file, style: { display: "" } }));
  const classes = new Set();
  const timers = [];
  const context = loadUi({
    document: { addEventListener() {}, querySelectorAll() { return jumps; } },
    setTimeout(fn) { timers.push(fn); }
  });
  context.runTimers = () => { timers.splice(0).forEach(fn => fn()); };
  const helper = Object.create(context.DiffHelper.prototype);
  helper.dom = { diffList: { children: rows }, filterButton: { classList: {
    add(name) { classes.add(name); }, remove(name) { classes.delete(name); }
  } } };
  return { context, helper, rows, jumps, classes };
}

test("diff filters intersect and jump links follow the visible files", () => {
  const { helper, rows, jumps, classes } = page();
  helper.applyFilter("extension", "abap", false);
  helper.applyFilter("changed-by", "ME", false);
  helper.applyFilter("changed-by", "ME", true);
  assert.deepEqual(rows.map(row => row.style.display), ["none", "none", ""]);
  assert.deepEqual(jumps.map(row => row.style.display), ["none", "none", ""]);
  helper.applyFilter("object-type", "CLAS", false);
  helper.applyFilter("extension", "abap", true);
  assert.deepEqual(rows.map(row => row.style.display), ["none", "", "none"]);
  helper.applyFilter("object-type", "CLAS", true);
  helper.applyFilter("object-type", "CLAS", true);
  assert.equal(classes.has("bgorange"), false);
});

test("Only my changes preserves other filter categories when enabled and disabled", () => {
  const { helper, rows, classes } = page();
  helper.applyFilter("extension", "xml", false);
  helper.applyOnlyMyChangesFilter("ME", true);
  assert.deepEqual(rows.map(row => row.style.display), ["", "none", "none"]);
  helper.applyOnlyMyChangesFilter("ME", false);
  assert.deepEqual(rows.map(row => row.style.display), ["", "", "none"]);
  assert.equal(classes.has("bgorange"), true);
  helper.applyFilter("extension", "xml", true);
  assert.equal(classes.has("bgorange"), false);
});

test("jump scrolls to the exact path, not to a path that merely contains it", () => {
  const { context, helper, rows } = page();
  const scrolled = [];
  rows.forEach((row, i) => { row.scrollIntoView = () => scrolled.push(i); });

  helper.onJump({ target: { text: "/src/a.abap" } });
  context.runTimers();
  assert.deepEqual(scrolled, [0]);

  // A palette entry passes the title through as a plain string.
  helper.onJump("/src/a.abap.xml");
  context.runTimers();
  assert.deepEqual(scrolled, [0, 2]);
});

test("jump ignores an unknown path and tolerates quotes in it", () => {
  const { context, helper, rows } = page();
  const scrolled = [];
  rows.forEach((row, i) => { row.scrollIntoView = () => scrolled.push(i); });

  helper.onJump("/src/a.ab");       // prefix of a real path
  helper.onJump("/src/o'brien.abap");
  context.runTimers();
  assert.deepEqual(scrolled, []);
});

// The diff page with two files and its filter menu, rendered with the given page id
function renderedPage(storage, { pageId = "1", collapsed = false } = {}) {
  const classList = (...names) => {
    const set = new Set(names);
    return { contains: n => set.has(n), add: n => set.add(n), remove: n => set.delete(n) };
  };
  const listeners = {};
  const html = { scrollTop: 0 };
  const files = [["/a.abap", "abap"], ["/a.xml", "xml"]].map(([file, extension]) => {
    const content = { classList: collapsed ? classList("diff_content", "nodisplay") : classList("diff_content") };
    const icon = { classList: classList("icon", collapsed ? "icon-chevron-right" : "icon-chevron-down"),
      parentElement: { nextElementSibling: content } };
    return { className: "diff", style: { display: "" }, icon, content,
      getAttribute: name => ({ "data-file": file, "data-extension": extension })[name],
      querySelector: selector => selector === ".diff_content" ? content : icon };
  });
  const entries = ["abap", "xml"].map(text => {
    const attrs = { "data-aux": "extension", "data-check": "X" };
    const icon = { classList: classList("icon", "blue") };
    return { attrs, icon, children: [{ textContent: text, children: [icon] }],
      getAttribute: name => attrs[name], setAttribute(name, value) { attrs[name] = value; } };
  });
  const button = { classList: classList() };
  const elements = {
    "diff-list": { children: files, getAttribute: name => ({ "data-repo-key": "1", "data-page-id": pageId })[name] },
    "jump": {},
    "diff-filter": { parentNode: button, querySelectorAll: () => entries }
  };
  const context = loadUi({ sessionStorage: storage, setTimeout: () => 1, clearTimeout() {}, addEventListener(name, fn) { (listeners[name] = listeners[name] || []).push(fn); }, document: {
    addEventListener(name, fn) { (listeners[name] = listeners[name] || []).push(fn); },
    getElementById: id => elements[id],
    querySelector: () => html,
    querySelectorAll: () => []
  } });
  const helper = new context.DiffHelper({ ids: { jump: "jump", diffList: "diff-list", filterMenu: "diff-filter" } });
  const click = () => (listeners.click || []).forEach(fn => fn({ target: {} }));
  const resize = () => (listeners.resize || []).forEach(fn => fn({}));
  const scroll = () => (listeners.scroll || []).forEach(fn => fn({}));
  return { context, helper, files, entries, button, html, click, resize, scroll };
}

function memoryStorage() {
  const data = {};
  return { getItem: key => key in data ? data[key] : null, setItem(key, value) { data[key] = String(value); } };
}

test("rendering the same page again keeps filters, collapsed files and scroll position", () => {
  const storage = memoryStorage();
  const first = renderedPage(storage);
  first.helper.onFilter("extension", "xml", false);
  first.context.onDiffCollapse({ target: first.files[0].icon });
  first.html.scrollTop = 120;
  first.click();

  const again = renderedPage(storage);
  assert.deepEqual(again.files.map(file => file.style.display), ["", "none"]);
  assert.deepEqual(again.entries.map(entry => entry.attrs["data-check"]), ["X", ""]);
  assert.equal(again.entries[1].icon.classList.contains("grey"), true);
  assert.equal(again.button.classList.contains("bgorange"), true);
  assert.deepEqual(again.files.map(file => file.content.classList.contains("nodisplay")), [true, false]);
  assert.equal(again.html.scrollTop, 120);

  const other = renderedPage(storage, { pageId: "2" });
  assert.deepEqual(other.files.map(file => file.style.display), ["", ""]);
  assert.equal(other.files[0].content.classList.contains("nodisplay"), false);
  assert.equal(other.html.scrollTop, 0);
});

test("hiding all diffs is not undone by files that were expanded before", () => {
  const storage = memoryStorage();
  renderedPage(storage).click();
  const hidden = renderedPage(storage, { collapsed: true });
  assert.deepEqual(hidden.files.map(file => file.content.classList.contains("nodisplay")), [true, true]);
});

test("the diff page works without browser storage", () => {
  const page = renderedPage(undefined);
  page.helper.onFilter("extension", "xml", false);
  page.click();
  assert.equal(page.files[1].style.display, "none");
});

test("submitting right after scrolling keeps the latest scroll position", () => {
  const storage = memoryStorage();
  const first = renderedPage(storage);
  first.html.scrollTop = 120;
  first.click();
  first.html.scrollTop = 300;
  first.context.gHelper = first.helper;
  first.context.submitSapeventForm = () => {};
  new first.context.Patch().submitPatch("patch_commit");
  assert.equal(renderedPage(storage).html.scrollTop, 300);
});

test("invalid saved filters and collapsed files are ignored", () => {
  for (const invalid of [1, true, "x", {}, [null], [{}], [{ attr: 1, target: "xml" }]]) {
    const storage = memoryStorage();
    storage.setItem("diffPage", JSON.stringify({
      pageId: "1", excludedFilters: invalid, collapsedByDefault: false, collapsedFiles: invalid, scrollTop: 50
    }));
    const page = renderedPage(storage);
    const message = JSON.stringify(invalid);
    assert.deepEqual(page.files.map(file => file.style.display), ["", ""], message);
    assert.deepEqual(page.files.map(file => file.content.classList.contains("nodisplay")), [false, false], message);
    assert.equal(page.html.scrollTop, 50, message);
  }
});

// Files with rows of the given height. As in a browser, their place depends on scrollTop
function scrolledPage(storage, { width, rowHeight, scrollTop = 0, collapsed = false }) {
  const page = renderedPage(storage, { collapsed });
  const fileHeight = collapsed ? 30 : 100 * rowHeight;
  page.html.scrollTop = scrollTop;
  page.zoom = 1; // how much higher the rows have become
  page.files.forEach((file, i) => {
    const rect = (top, height) => ({ top: top - page.html.scrollTop, bottom: top + height - page.html.scrollTop });
    const rows = Array.from({ length: 100 }, (_, row) => ({
      getBoundingClientRect: () => rect((i * fileHeight + row * rowHeight) * page.zoom, rowHeight * page.zoom)
    }));
    file.getBoundingClientRect = () => rect(i * fileHeight * page.zoom, fileHeight * page.zoom);
    file.querySelectorAll = () => rows;
  });
  page.helper.dom.diffList.offsetWidth = width;
  return page;
}

test("a narrower page shows the same line at the same place", () => {
  const storage = memoryStorage();
  // Second file, row 20, 5 pixels are scrolled out
  scrolledPage(storage, { width: 1000, rowHeight: 10, scrollTop: 1205 }).helper.saveState();
  const state = JSON.parse(storage.getItem("diffPage"));
  assert.deepEqual(state.anchor, { width: 1000, file: "/a.xml", row: 20, top: -5 });

  const narrow = scrolledPage(memoryStorage(), { width: 600, rowHeight: 20 });
  narrow.helper.restoreState(state);
  assert.equal(narrow.html.scrollTop, 100 * 20 + 20 * 20 + 5);

  const same = scrolledPage(memoryStorage(), { width: 1000, rowHeight: 20 });
  same.helper.restoreState(state);
  assert.equal(same.html.scrollTop, 1205);
});

test("collapsed files and invalid places are no problem for the scroll position", () => {
  const storage = memoryStorage();
  scrolledPage(storage, { width: 1000, rowHeight: 10, scrollTop: 40, collapsed: true }).helper.saveState();
  const state = JSON.parse(storage.getItem("diffPage"));
  assert.deepEqual(state.anchor, { width: 1000, file: "/a.xml", row: 0, top: -10 });

  [1, "x", {}, { row: "1", top: 0 }, { width: 1, file: "/gone", row: 1, top: 0 }].forEach(anchor => {
    const page = scrolledPage(memoryStorage(), { width: 600, rowHeight: 20, collapsed: true });
    page.helper.restoreState(Object.assign({}, state, { anchor }));
    assert.equal(page.html.scrollTop, 40, JSON.stringify(anchor));
  });
});

test("resizing right after rendering keeps the line in place", () => {
  const page = scrolledPage(memoryStorage(), { width: 1000, rowHeight: 10, scrollTop: 1205 });
  page.helper.keepState(); // now with the rows
  page.helper.dom.diffList.offsetWidth = 600;
  page.zoom = 2;
  page.resize();
  assert.equal(page.html.scrollTop, 2 * 1200 + 5);
});

test("resizing right after scrolling keeps the latest line in place", () => {
  const page = scrolledPage(memoryStorage(), { width: 1000, rowHeight: 10, scrollTop: 205 });
  page.click();
  page.html.scrollTop = 1205;
  page.scroll(); // the position is saved later
  page.helper.dom.diffList.offsetWidth = 600;
  page.zoom = 2;
  page.scroll(); // some browsers report this before the resize
  page.resize();
  assert.equal(page.html.scrollTop, 2 * 1200 + 5);
});

test("resizing the window keeps the line in place", () => {
  const page = scrolledPage(memoryStorage(), { width: 1000, rowHeight: 10, scrollTop: 1205 });
  page.click();
  page.helper.dom.diffList.offsetWidth = 600;
  page.zoom = 2;
  page.resize();
  assert.equal(page.html.scrollTop, 2 * 1200 + 5);

  page.resize(); // only the height has changed
  assert.equal(page.html.scrollTop, 2 * 1200 + 5);

  page.helper.dom.diffList.offsetWidth = 1000;
  page.zoom = 1;
  page.resize();
  assert.equal(page.html.scrollTop, 1205);
});
