import { diff } from '../miso/dom';
import { vnode, vtext, vcomp, vfrag } from '../miso/smart';
import { VTree, DOMRef } from '../miso/types';
import { test, expect, describe, afterEach } from 'bun:test';
import { drawingContext } from '../miso/context/dom';

/* reset DOM */
afterEach(() => {
  document.body.innerHTML = '';
});

/* A component, mounted the way the runtime does it: the component's tree is
   drawn into the parent it is given (so it lands at the end of that parent),
   and the tree is handed back to the differ. */
function comp(key: string | null, tree: () => VTree<DOMRef>): VTree<DOMRef> {
  return vcomp<DOMRef>({
    key,
    mount: (parent: DOMRef) => {
      const componentTree = tree();
      diff<DOMRef>(null, componentTree, parent, drawingContext);
      return { componentId: 1 as any, componentTree };
    },
    unmount: () => {},
  });
}

/* Link siblings the way the runtime does when it builds a child list
   ('procreate' in Runtime.hs sets nextSibling on each child). The differ uses
   these links to find what follows a fragment that owns no DOM nodes. */
function linked(kids: Array<VTree<DOMRef>>): Array<VTree<DOMRef>> {
  kids.forEach((kid, i) => {
    kid.nextSibling = kids[i + 1] ?? null;
  });
  return kids;
}

const el = (tag: string, text: string, key: string | null = null) =>
  vnode<DOMRef>({ tag, key, children: [vtext<DOMRef>(text)] });

/* "tag:text" for each element child, in DOM order */
function domChildren(parent: Element): string[] {
  return Array.from(parent.children).map((child) => `${child.tagName.toLowerCase()}:${child.textContent ?? ''}`);
}

/* Render 'from', diff it to 'to', and return the root element. Each argument
   builds a fresh tree, since a vtree cannot be diffed twice. */
function render(from: () => VTree<DOMRef>, to: () => VTree<DOMRef>): Element {
  const host = document.createElement('div');
  document.body.appendChild(host);
  const current = from();
  diff<DOMRef>(null, current, host, drawingContext);
  diff<DOMRef>(current, to(), host, drawingContext);
  return host.firstElementChild as Element;
}

/* The same, drawn from scratch: what the DOM should look like */
function fresh(to: () => VTree<DOMRef>): Element {
  const host = document.createElement('div');
  diff<DOMRef>(null, to(), host, drawingContext);
  return host.firstElementChild as Element;
}

/* a component that renders nothing */
const empty = (key: string) => comp(key, () => vfrag<DOMRef>([]));

/* a component that renders two nodes */
const pair = (key: string) => comp(key, () => vfrag<DOMRef>([el('i', 'a'), el('u', 'b')]));

/* the list on its own, and as a keyed fragment with siblings around it */
const layouts: Array<(kids: Array<VTree<DOMRef>>) => VTree<DOMRef>> = [
  (kids) => vnode<DOMRef>({ tag: 'ul', children: linked(kids) }),
  (kids) => vnode<DOMRef>({ tag: 'ul', children: linked([vfrag<DOMRef>(linked(kids), 'frag'), el('hr', '', 'tail')]) }),
  (kids) => vnode<DOMRef>({ tag: 'ul', children: linked([el('b', 'head', 'head'), vfrag<DOMRef>(linked(kids), 'frag'), el('hr', '', 'tail')]) }),
];

/* every list of up to three distinct keys */
function listsOf(keys: string[]): string[][] {
  const lists: string[][] = [];
  const go = (acc: string[]) => {
    if (acc.length) lists.push(acc.slice());
    if (acc.length === 3) return;
    for (const k of keys) {
      if (!acc.includes(k)) {
        acc.push(k);
        go(acc);
        acc.pop();
      }
    }
  };
  go([]);
  return lists;
}

/* diff every list into every other list, in every layout, and compare the
   result with the same tree drawn from scratch */
function mismatches(keys: string[], item: (key: string) => VTree<DOMRef>): string[] {
  const wrong: string[] = [];
  const lists = listsOf(keys);
  layouts.forEach((layout, i) => {
    for (const from of lists) {
      for (const to of lists) {
        const got = render(() => layout(from.map(item)), () => layout(to.map(item))).innerHTML;
        const want = fresh(() => layout(to.map(item))).innerHTML;
        if (got !== want) wrong.push(`layout ${i}: [${from}] -> [${to}] gave ${got}, want ${want}`);
        document.body.innerHTML = '';
      }
    }
  });
  return wrong;
}

/* A keyed child that owns no DOM nodes cannot be an insertion anchor itself.
   syncChildren then looked for the next sibling through the vtree's
   nextSibling links, which describe the order before the sync and stop at the
   end of the list. New and moved nodes were appended to the parent instead:
   out of order, or after the sibling that follows a fragment. */
describe('keyed child that renders nothing', () => {
  test('Should not misplace a node inserted where an empty component was moved from', () => {
    const ul = render(
      () => vnode<DOMRef>({ tag: 'ul', children: linked([el('li', '1', '1'), empty('e')]) }),
      () => vnode<DOMRef>({ tag: 'ul', children: linked([el('li', '2', '2'), el('li', '1', '1')]) }),
    );
    expect(domChildren(ul)).toEqual(['li:2', 'li:1']);
  });

  test('Should append after a kept node when an empty component came first', () => {
    const ul = render(
      () => vnode<DOMRef>({ tag: 'ul', children: linked([empty('e'), el('li', '1', '1')]) }),
      () => vnode<DOMRef>({ tag: 'ul', children: linked([el('li', '1', '1'), el('li', '2', '2')]) }),
    );
    expect(domChildren(ul)).toEqual(['li:1', 'li:2']);
  });

  test('Should place a multi-node component correctly next to an empty one', () => {
    const ul = render(
      () => vnode<DOMRef>({ tag: 'ul', children: linked([el('li', '1', '1'), empty('e')]) }),
      () => vnode<DOMRef>({ tag: 'ul', children: linked([pair('p'), el('li', '1', '1')]) }),
    );
    expect(domChildren(ul)).toEqual(['i:a', 'u:b', 'li:1']);
  });

  test('Should keep a replacement inside a keyed fragment, before the fragment\'s next sibling', () => {
    const tree = (kids: Array<VTree<DOMRef>>) =>
      vnode<DOMRef>({ tag: 'ul', children: linked([vfrag<DOMRef>(linked(kids), 'frag'), el('hr', '', 'tail')]) });
    const ul = render(() => tree([empty('e')]), () => tree([el('li', '1', '1')]));
    expect(domChildren(ul)).toEqual(['li:1', 'hr:']);
  });

  test('Should keep several replacements inside a keyed fragment, in order', () => {
    const tree = (kids: Array<VTree<DOMRef>>) =>
      vnode<DOMRef>({ tag: 'ul', children: linked([vfrag<DOMRef>(linked(kids), 'frag'), el('hr', '', 'tail')]) });
    const ul = render(() => tree([empty('e')]), () => tree([el('li', '2', '2'), el('li', '1', '1')]));
    expect(domChildren(ul)).toEqual(['li:2', 'li:1', 'hr:']);
  });

  test('Should match a fresh render for every keyed list of up to three children', () => {
    const item = (key: string) =>
      key === 'e' ? empty(key) : key === 'p' ? pair(key) : el('li', key, key);
    expect(mismatches(['1', '2', '3', 'e', 'p'], item)).toEqual([]);
  });
});
