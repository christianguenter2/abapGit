const assert = require("node:assert/strict");
const test = require("node:test");

const loadUi = require("./load-ui.cjs");

// An in-page popup (zcl_abapgit_gui_in_page_modal) over a page. Focus starts on
// the page behind it, as after rendering: nothing in the popup has it yet.
function popup(items = ["first", "middle", "last"]) {
  const listeners = {};
  const document = {
    activeElement: null,
    addEventListener(name, fn) { listeners[name] = fn; },
    getElementById(id) { return id === "modal" ? modal : null; }
  };
  const element = (name, attrs = {}) => ({
    name,
    disabled: Boolean(attrs.disabled),
    offsetWidth: attrs.hidden ? 0 : 10,
    offsetHeight: attrs.hidden ? 0 : 10,
    getClientRects() { return attrs.hidden ? [] : [{}]; },
    getAttribute(attr) { return attrs[attr] === undefined ? null : attrs[attr]; },
    focus() { document.activeElement = this; }
  });
  const elements = items.map(item => typeof item === "string" ? element(item) : element(item.name, item));
  const modal = { querySelectorAll() { return elements; } };
  const pageLink = element("page link");
  document.activeElement = pageLink;
  const context = loadUi({ document });
  for (const name in listeners) delete listeners[name]; // only what trapFocus registers
  context.trapFocus();
  return {
    tab(shiftKey = false) {
      let prevented = false;
      listeners.keydown({ key: "Tab", keyCode: 9, shiftKey, preventDefault() { prevented = true; } });
      return prevented;
    },
    focus(name) { elements.find(item => item.name === name).focus(); },
    get focused() { return document.activeElement.name; },
    listeners
  };
}

test("Tab from the page behind the popup goes to the popup's first control", () => {
  const page = popup();
  assert.equal(page.tab(), true);
  assert.equal(page.focused, "first");
});

test("Shift+Tab from the page behind the popup goes to the popup's last control", () => {
  const page = popup();
  assert.equal(page.tab(true), true);
  assert.equal(page.focused, "last");
});

test("Tab wraps around at both ends of the popup", () => {
  const page = popup();
  page.focus("last");
  assert.equal(page.tab(), true);
  assert.equal(page.focused, "first");
  assert.equal(page.tab(true), true);
  assert.equal(page.focused, "last");
});

test("Tab inside the popup is left to the browser", () => {
  const page = popup();
  page.focus("middle");
  assert.equal(page.tab(), false);
  assert.equal(page.tab(true), false);
});

test("hidden, disabled and tabindex=-1 controls are not tab stops", () => {
  const page = popup([{ name: "hidden", hidden: true }, "first", { name: "submit", tabindex: "-1" },
    "last", { name: "disabled", disabled: true }]);
  assert.equal(page.tab(), true);
  assert.equal(page.focused, "first");
  page.focus("last");
  assert.equal(page.tab(), true);
  assert.equal(page.focused, "first");
});

test("a page without a popup gets no focus trap", () => {
  const listeners = {};
  const context = loadUi({ document: { addEventListener(name, fn) { listeners[name] = fn; },
    getElementById() { return null; } } });
  for (const name in listeners) delete listeners[name];
  context.trapFocus();
  assert.equal(listeners.keydown, undefined);
});

// The page beside the popup: a link, a line checkbox in its cell, a collapse icon, the
// Jump and Filter menus, an error message, the hotkeys and the popup itself
function besidePage() {
  const listeners = {};
  const node = (nodeName, { id = "", type } = {}, ...children) => {
    const classes = new Set();
    const element = { nodeName, id, type, disabled: false, children, firstElementChild: children[0] || null,
      parentNode: null, classList: { add: name => classes.add(name), contains: name => classes.has(name) } };
    children.forEach((child, i) => { child.parentNode = element; child.nextElementSibling = children[i + 1] || null; });
    return element;
  };
  const link = (id, action) => Object.assign(node("A", { id }), {
    getAttribute: name => name === "data-sapevent" && action || null
  });
  const items = {
    refresh: link("refresh_all"), back: link("", "go_back"), home: link("", "go_home"), icon: node("I"), code: node("TD"),
    checkbox: node("INPUT", { type: "checkbox", id: "patch_line_1_1_1" }),
    jumpTitle: link(""), jump: link("li_jump_1"), filter: link(""), close: link(""), closeHotkeys: link(""), cancel: link(""),
    popupCheckbox: node("INPUT", { type: "checkbox" })
  };
  items.linkIcon = node("I");
  items.link = Object.assign(node("A", {}, items.linkIcon), { getAttribute: () => null });
  items.cell = node("TD", {}, items.checkbox);
  const body = node("BODY", {}, items.refresh, items.back, items.home, items.link, items.icon,
    node("TR", {}, items.cell, items.code),
    node("LI", {}, items.jumpTitle, node("UL", { id: "jump" }, node("LI", {}, items.jump))),
    node("UL", { id: "diff-filter" }, node("LI", {}, items.filter)),
    node("DIV", { id: "message" }, items.close),
    node("DIV", { id: "hotkeys" }, items.closeHotkeys),
    node("DIV", { id: "modal" }, items.cancel, node("LABEL", {}, items.popupCheckbox)));
  const document = {
    body,
    addEventListener(name, fn, capture) { if (capture) listeners[name] = fn; },
    querySelectorAll() {
      return Object.values(items).filter(item => item.nodeName === "A" || item.nodeName === "INPUT");
    }
  };
  body.parentNode = document;
  const context = loadUi({ document });
  context.lockPageBesidePopup();
  const click = name => {
    const calls = [];
    listeners.click({ target: items[name], preventDefault() { calls.push("prevented"); },
      stopPropagation() { calls.push("stopped"); } });
    return calls.length === 2 ? "locked" : "usable";
  };
  return { items, body, click };
}

test("beside the popup, the page can be read but not left or changed", () => {
  const { items, body, click } = besidePage();
  assert.equal(body.classList.contains("beside-popup"), true);
  ["refresh", "home", "link", "linkIcon", "checkbox", "cell"].forEach(name => assert.equal(click(name), "locked", name));
  ["back", "icon", "code", "jumpTitle", "jump", "filter", "close", "closeHotkeys", "cancel", "popupCheckbox"]
    .forEach(name => assert.equal(click(name), "usable", name));
  assert.equal(items.checkbox.disabled, true);
  assert.equal(items.popupCheckbox.disabled, false);
  assert.equal(items.refresh.classList.contains("locked"), true);
  assert.equal(items.jump.classList.contains("locked"), false);
});
