import { diff } from '../miso/dom';
import { vnode, vnodeKeyed, vfragKeyed, vtextKeyed } from '../miso/smart';
import { VNode, VTree, DOMRef } from '../miso/types';
import { test, expect, describe, afterEach } from 'bun:test';
import { drawingContext } from '../miso/context/dom';

/* reset DOM */
afterEach(() => {
  document.body.innerHTML = '';
});

/* "tag:text" for each DOM child of a node, in DOM order */
function domChildren(node: VNode<DOMRef>): string[] {
  return Array.from(node.domRef.childNodes).map(
    (child) => `${child.nodeName.toLowerCase()}:${child.textContent ?? ''}`,
  );
}

/* diff one list of children into another under a fresh parent, return the new parent */
function diffKids(from: Array<VTree<DOMRef>>, to: Array<VTree<DOMRef>>): VNode<DOMRef> {
  const currentNode = vnode<DOMRef>({ children: from });
  diff<DOMRef>(null, currentNode, document.body, drawingContext);
  const newNode = vnode<DOMRef>({ children: to });
  diff<DOMRef>(currentNode, newNode, document.body, drawingContext);
  return newNode;
}

const li = (key: string) => vnodeKeyed<DOMRef>('li', key);
const p = (key: string) => vnodeKeyed<DOMRef>('p', key);
const span = () => vnode<DOMRef>({ tag: 'span' });
const frag = (key: string, kids: Array<VTree<DOMRef>>) => vfragKeyed<DOMRef>(key, kids);

/* When no end of the window matches, syncChildren searches the old list for
   the new first key and moves that node to the front. If the node also changed
   tag, diff replaces it; the move then used the old, detached element, putting
   it back in the DOM and leaving the replacement where the old one had been. */
describe('keyed child moved to the front and replaced under the same key', () => {
  test('Should move the replacement, not the old element', () => {
    const newNode = diffKids([li('1'), li('2'), li('3')], [p('2'), li('4'), li('5')]);
    expect(domChildren(newNode)).toEqual(['p:2', 'li:4', 'li:5']);
  });

  test('Should move the replacement when other old nodes are kept', () => {
    const newNode = diffKids(
      [li('1'), li('2'), li('3'), li('4')],
      [p('3'), li('1'), li('5'), li('6')],
    );
    expect(domChildren(newNode)).toEqual(['p:3', 'li:1', 'li:5', 'li:6']);
  });

  test('Should not put the old element back in the DOM', () => {
    const old = li('2');
    const newNode = diffKids([li('1'), old, li('3')], [p('2'), li('4'), li('5')]);
    expect(document.body.contains(old.domRef)).toBe(false);
    expect(newNode.domRef.childNodes.length).toBe(3);
    for (let i = 0; i < newNode.children.length; i++) {
      expect(newNode.domRef.childNodes[i]).toBe((newNode.children[i] as VNode<DOMRef>).domRef);
    }
  });

  test('Should still move a node whose tag did not change', () => {
    const moved = li('2');
    const newNode = diffKids([li('1'), moved, li('3')], [li('2'), li('4'), li('5')]);
    expect(domChildren(newNode)).toEqual(['li:2', 'li:4', 'li:5']);
    expect(newNode.domRef.childNodes[0]).toBe(moved.domRef);
  });

  test('Should move two replacements in a row', () => {
    const newNode = diffKids(
      [li('1'), li('2'), li('3'), li('4')],
      [p('2'), p('3'), li('9'), li('8')],
    );
    expect(domChildren(newNode)).toEqual(['p:2', 'p:3', 'li:9', 'li:8']);
  });

  test('Should move a fragment that replaces an element', () => {
    const newNode = diffKids(
      [li('1'), li('2'), li('3')],
      [frag('2', [span(), span()]), li('4'), li('5')],
    );
    expect(domChildren(newNode)).toEqual(['span:', 'span:', 'li:4', 'li:5']);
  });

  test('Should move an element that replaces a fragment', () => {
    const newNode = diffKids(
      [li('1'), frag('2', [span(), span()]), li('3')],
      [li('2'), li('4'), li('5')],
    );
    expect(domChildren(newNode)).toEqual(['li:2', 'li:4', 'li:5']);
  });

  test('Should move every child of a fragment that grows as it moves', () => {
    const newNode = diffKids(
      [li('1'), frag('2', [span()]), li('3')],
      [frag('2', [span(), span(), span()]), li('4'), li('5')],
    );
    expect(domChildren(newNode)).toEqual(['span:', 'span:', 'span:', 'li:4', 'li:5']);
  });

  test('Should move an element that replaces an empty fragment', () => {
    const newNode = diffKids([li('1'), frag('2', []), li('3')], [p('2'), li('4'), li('5')]);
    expect(domChildren(newNode)).toEqual(['p:2', 'li:4', 'li:5']);
  });

  test('Should move an element that replaces keyed text', () => {
    const newNode = diffKids(
      [li('1'), vtextKeyed<DOMRef>('x', '2'), li('3')],
      [p('2'), li('4'), li('5')],
    );
    expect(domChildren(newNode)).toEqual(['p:2', 'li:4', 'li:5']);
  });
});

/* The other branches of syncChildren that move a keyed child, for the same
   change (a move and a new tag or type in one update). */
describe('keyed child moved by an end match and replaced under the same key', () => {
  test('Should replace a child moved from the back to the front', () => {
    const newNode = diffKids([li('1'), li('2'), li('3')], [p('3'), li('1'), li('2')]);
    expect(domChildren(newNode)).toEqual(['p:3', 'li:1', 'li:2']);
  });

  test('Should replace a child moved from the front to the back', () => {
    const newNode = diffKids([li('1'), li('2'), li('3')], [li('2'), li('3'), p('1')]);
    expect(domChildren(newNode)).toEqual(['li:2', 'li:3', 'p:1']);
  });

  test('Should replace both children of a swap', () => {
    const newNode = diffKids([li('1'), li('2'), li('3')], [p('3'), li('2'), p('1')]);
    expect(domChildren(newNode)).toEqual(['p:3', 'li:2', 'p:1']);
  });

  test('Should replace a child matched at the back, after new children', () => {
    const newNode = diffKids([li('1'), li('2')], [li('3'), li('4'), p('2')]);
    expect(domChildren(newNode)).toEqual(['li:3', 'li:4', 'p:2']);
  });

  test('Should place an element that replaces an empty fragment moved to the back', () => {
    const newNode = diffKids([frag('1', []), li('2'), li('3')], [li('2'), li('3'), p('1')]);
    expect(domChildren(newNode)).toEqual(['li:2', 'li:3', 'p:1']);
  });

  /* The back-to-front branch used to move the old node before diff. An empty
     fragment has nothing to move, so the p stayed at the back (li 1, li 2, p 3). */
  test('Should place an element that replaces an empty fragment moved to the front', () => {
    const newNode = diffKids([li('1'), li('2'), frag('3', [])], [p('3'), li('1'), li('2')]);
    expect(domChildren(newNode)).toEqual(['p:3', 'li:1', 'li:2']);
  });
});
