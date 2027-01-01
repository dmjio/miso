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

/* a component whose view is another component, which renders <s>in</s> */
const nested = (key: string | null) => comp(key, () => comp(null, () => el('s', 'in')));

/* a component whose view is another component, which renders two nodes */
const nestedPair = (key: string | null) =>
  comp(key, () => comp(null, () => vfrag<DOMRef>([el('i', 'a'), el('u', 'b')])));

/* the list on its own, and as a keyed fragment with siblings around it */
const layouts: Array<(kids: Array<VTree<DOMRef>>) => VTree<DOMRef>> = [
  (kids) => vnode<DOMRef>({ tag: 'ul', children: kids }),
  (kids) => vnode<DOMRef>({ tag: 'ul', children: [vfrag<DOMRef>(kids, 'frag'), el('hr', '', 'tail')] }),
  (kids) => vnode<DOMRef>({ tag: 'ul', children: [el('b', 'head', 'head'), vfrag<DOMRef>(kids, 'frag'), el('hr', '', 'tail')] }),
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

/* mount() draws a component at the end of its parent, and mountComponent then
   moves it to where it belongs. That move was skipped when the component's
   root was itself a component, so it stayed at the end, and a node it was
   meant to replace was left in the DOM. */
describe('component whose root is another component', () => {
  test('Should be inserted before a keyed sibling', () => {
    const ul = render(
      () => vnode<DOMRef>({ tag: 'ul', children: [el('li', '1', '1')] }),
      () => vnode<DOMRef>({ tag: 'ul', children: [nested('c'), el('li', '1', '1')] }),
    );
    expect(domChildren(ul)).toEqual(['s:in', 'li:1']);
  });

  test('Should be inserted before a keyed sibling when it owns several nodes', () => {
    const ul = render(
      () => vnode<DOMRef>({ tag: 'ul', children: [el('li', '1', '1')] }),
      () => vnode<DOMRef>({ tag: 'ul', children: [nestedPair('c'), el('li', '1', '1')] }),
    );
    expect(domChildren(ul)).toEqual(['i:a', 'u:b', 'li:1']);
  });

  test('Should replace an unkeyed node in place', () => {
    const ul = render(
      () => vnode<DOMRef>({ tag: 'ul', children: [el('li', 'old'), el('hr', '')] }),
      () => vnode<DOMRef>({ tag: 'ul', children: [nested(null), el('hr', '')] }),
    );
    expect(domChildren(ul)).toEqual(['s:in', 'hr:']);
  });

  test('Should replace an unkeyed node in place when it owns several nodes', () => {
    const ul = render(
      () => vnode<DOMRef>({ tag: 'ul', children: [el('li', 'old'), el('hr', '')] }),
      () => vnode<DOMRef>({ tag: 'ul', children: [nestedPair(null), el('hr', '')] }),
    );
    expect(domChildren(ul)).toEqual(['i:a', 'u:b', 'hr:']);
  });

  test('Should land inside a keyed fragment, before the fragment\'s next sibling', () => {
    const tree = (kids: Array<VTree<DOMRef>>) =>
      vnode<DOMRef>({ tag: 'ul', children: [vfrag<DOMRef>(kids, 'frag'), el('hr', '', 'tail')] });
    const ul = render(() => tree([el('li', '1', '1')]), () => tree([nested('c')]));
    expect(domChildren(ul)).toEqual(['s:in', 'hr:']);
  });

  test('Should still be appended after a keyed sibling', () => {
    const ul = render(
      () => vnode<DOMRef>({ tag: 'ul', children: [el('li', '1', '1')] }),
      () => vnode<DOMRef>({ tag: 'ul', children: [el('li', '1', '1'), nested('c')] }),
    );
    expect(domChildren(ul)).toEqual(['li:1', 's:in']);
  });

  test('Should match a fresh render for every keyed list of up to three children', () => {
    const item = (key: string) =>
      key === 'n' ? nested(key) : key === 'p' ? nestedPair(key) : el('li', key, key);
    expect(mismatches(['1', '2', 'n', 'p'], item)).toEqual([]);
  });
});
