import { diff } from '../miso/dom';
import { vnode, vnodeKeyed, vtextKeyed } from '../miso/smart';
import { VNode, VTree, DOMRef } from '../miso/types';
import { test, expect, describe, afterEach } from 'bun:test';
import { drawingContext } from '../miso/context/dom';

/* reset DOM */
afterEach(() => {
  document.body.innerHTML = '';
});

/* "tag:text" for each DOM child of a node, in DOM order ("#text:..." for text nodes) */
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

/* A keyed child that keeps its key but changes tag (or type) is replaced by
   diff. When it was matched from the back of the list, the replaced (detached)
   node used to stay in the old list and was then used as the insertion anchor
   for a new sibling, which threw in insertBefore. */
describe('keyed child replaced under the same key', () => {
  test('Should insert a new node in front of a keyed node whose tag changed', () => {
    const newNode = diffKids(
      [vnodeKeyed<DOMRef>('li', '1')],
      [vnodeKeyed<DOMRef>('li', '3'), vnodeKeyed<DOMRef>('p', '1')],
    );
    expect(domChildren(newNode)).toEqual(['li:3', 'p:1']);
  });

  test('Should insert a new node between a kept node and a keyed node whose tag changed', () => {
    const newNode = diffKids(
      [vnodeKeyed<DOMRef>('li', '1'), vnodeKeyed<DOMRef>('li', '2')],
      [vnodeKeyed<DOMRef>('li', '1'), vnodeKeyed<DOMRef>('li', '3'), vnodeKeyed<DOMRef>('p', '2')],
    );
    expect(domChildren(newNode)).toEqual(['li:1', 'li:3', 'p:2']);
  });

  test('Should insert a new node in front of a keyed text node that became an element', () => {
    const newNode = diffKids(
      [vtextKeyed<DOMRef>('one', '1')],
      [vnodeKeyed<DOMRef>('li', '3'), vnodeKeyed<DOMRef>('p', '1')],
    );
    expect(domChildren(newNode)).toEqual(['li:3', 'p:1']);
  });

  test('Should leave only the new nodes in the DOM', () => {
    const old = vnodeKeyed<DOMRef>('li', '1');
    const newNode = diffKids([old], [vnodeKeyed<DOMRef>('li', '3'), vnodeKeyed<DOMRef>('p', '1')]);
    expect(newNode.domRef.childNodes.length).toBe(2);
    expect(document.body.contains(old.domRef)).toBe(false);
    for (let i = 0; i < newNode.children.length; i++) {
      expect(newNode.domRef.childNodes[i]).toBe((newNode.children[i] as VNode<DOMRef>).domRef);
    }
  });
});
