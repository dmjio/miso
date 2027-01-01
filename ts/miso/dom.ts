import { Class, Mount, DrawingContext, CSS, EventKey, VNode, VFrag, VText, VComp, VTree, Props, VTreeType, OP } from './types';
import { forEachDOMRef, getFirstDOMRef, getLastDOMRef, onBTS, onMTS } from './util';

/* virtual-dom diffing algorithm, applies patches as detected */
export function diff<T>(c: VTree<T>, n: VTree<T>, parent: T, context: DrawingContext<T>): void {
    if (!c && !n) return;
    else if (!c) create(n, parent, context);
    else if (!n) destroy(c, parent, context);
    else if (c.type === VTreeType.VText && n.type === VTreeType.VText) {
        diffVText(c, n, context);
    }
    else if (c.type === VTreeType.VComp && n.type === VTreeType.VComp) {
        if (n.key === c.key) {
          n.child = c.child;
          n.componentId = c.componentId;
          if (c.child) c.child.parent = n;
          if (n.diffProps) n.diffProps();
          return;
        }
        replace(c, n, parent, context);
    }
    else if (c.type === VTreeType.VFrag && n.type === VTreeType.VFrag) {
        if (n.key === c.key) {
          // Snapshot the DOM anchor *before* any mutations so growing the VFrag
          // inserts new nodes at the correct position (before the following sibling).
          const lastRef = getLastDOMRef(c);
          const endAnchor = lastRef
            ? (lastRef as unknown as Node).nextSibling as unknown as T | null
            : context.nextSibling(c);
          diffChildren(c.children, n.children, parent, context, endAnchor);
        } else {
          replace(c, n, parent, context);
        }
    }
    else if (c.type === VTreeType.VNode && n.type === VTreeType.VNode) {
        if (n.tag === c.tag && n.key === c.key) {
          n.domRef = c.domRef;
          diffAttrs(c, n, context);
        } else {
          replace(c, n, parent, context);
        }
    }
    else
      replace(c, n, parent, context);
}

function diffVText<T>(c: VText<T>, n: VText<T>, context : DrawingContext<T>): void {
  if (c.text !== n.text) context.setTextContent(c.domRef, n.text);
  n.domRef = c.domRef;
  return;
}

// replace everything function
function replace<T>(c: VTree<T>, n: VTree<T>, parent: T, context : DrawingContext<T>): void {
  // VFrag spans multiple DOM nodes — destroy all, then create n at the same position
  if (c.type === VTreeType.VFrag) {
    const lastRef = getLastDOMRef(c);
    const anchor = lastRef
      ? (lastRef as unknown as Node).nextSibling as unknown as T | null
      : context.nextSibling(c);
    destroy(c, parent, context);
    if (anchor) {
      createElement(parent, OP.INSERT_BEFORE, anchor, n, context);
    } else {
      create(n, parent, context);
    }
    return;
  }
  // step1 : prepare to delete, unmount things
  switch (c.type) {
      case VTreeType.VText:
          break;
      default:
          callBeforeDestroyedRecursive(c);
          break;
  }

  // For VComp whose child spans multiple DOM nodes (e.g. VFrag child), we must
  // remove ALL old DOM refs, not just the first one, before inserting new nodes.
  const firstRef = getFirstDOMRef(c);
  const lastRef  = getLastDOMRef(c);
  if (!firstRef || !lastRef) {
    const anchor = context.nextSibling(c);
    if (anchor) {
      createElement(parent, OP.INSERT_BEFORE, anchor, n, context);
    } else {
      create(n, parent, context);
    }
  } else if ((firstRef as unknown as Node) !== (lastRef as unknown as Node)) {
    // Multi-DOM node: anchor-based insert-then-remove
    const anchor = (lastRef as unknown as Node).nextSibling as unknown as T | null;
    forEachDOMRef(c, ref => context.removeChild(parent, ref));
    if (anchor) {
      createElement(parent, OP.INSERT_BEFORE, anchor, n, context);
    } else {
      create(n, parent, context);
    }
  } else {
    createElement(parent, OP.REPLACE, firstRef, n, context);
  }

  // step 3: call destroyed hooks, call created hooks
  switch (c.type) {
      case VTreeType.VText:
          break;
      default:
          callDestroyedRecursive(c);
          break;
  }
}

// destroy vtext, vnode, vcomp
function destroy<T>(c: VTree<T>, parent: T, context: DrawingContext<T>): void {
  // step 1: invoke destroy pre-hooks on vnode and vcomp
  switch (c.type) {
      case VTreeType.VText:
          break;
      case VTreeType.VFrag:
          for (const child of c.children) destroy(child, parent, context);
          return;
      default:
          callBeforeDestroyedRecursive(c);
          break;
  }
  // step 2: destroy
  forEachDOMRef(c, ref => context.removeChild(parent, ref));
  // step 3: invoke post-hooks for vnode and vcomp
  switch (c.type) {
      case VTreeType.VText:
          break;
      default:
          callDestroyedRecursive(c);
          break;
  }
}

// ** recursive calls to hooks
function callDestroyedRecursive<T>(c: VNode<T> | VComp<T> | VFrag<T>): void {
  if (c.type === VTreeType.VFrag) {
    for (const child of c.children)
      if (child.type !== VTreeType.VText) callDestroyedRecursive(child as VNode<T> | VComp<T> | VFrag<T>);
    return;
  }
  callDestroyed(c as VNode<T> | VComp<T>);
  switch (c.type) {
    case VTreeType.VNode:
      for (const child of c.children)
        if (child.type !== VTreeType.VText) callDestroyedRecursive(child as VNode<T> | VComp<T> | VFrag<T>);
      break;
    case VTreeType.VComp:
      if (c.child && c.child.type !== VTreeType.VText)
        callDestroyedRecursive(c.child as VNode<T> | VComp<T> | VFrag<T>);
      break;
  }
}

function callDestroyed<T>(c: VNode<T> | VComp<T>): void {
  if (c.type === VTreeType.VNode && c.onDestroyed) c.onDestroyed(c.domRef);
  if (c.type === VTreeType.VComp) unmountComponent(c);
}

function callBeforeDestroyed<T>(c: VNode<T> | VComp<T>): void {
  switch (c.type) {
      case VTreeType.VComp:
          break;
      case VTreeType.VNode:
          if (c.onBeforeDestroyed) c.onBeforeDestroyed(c.domRef);
          break;
      default:
          break;
  }
}

function callBeforeDestroyedRecursive<T>(c: VNode<T> | VComp<T> | VFrag<T>): void {
  if (c.type === VTreeType.VFrag) {
    for (const child of c.children)
      if (child.type !== VTreeType.VText) callBeforeDestroyedRecursive(child as VNode<T> | VComp<T> | VFrag<T>);
    return;
  }
  callBeforeDestroyed(c as VNode<T> | VComp<T>);
  switch (c.type) {
    case VTreeType.VNode:
      for (const child of c.children) {
         if (child.type === VTreeType.VText) continue;
         callBeforeDestroyedRecursive(child as VNode<T> | VComp<T> | VFrag<T>);
      }
      break;
    case VTreeType.VComp:
      if (c.child && c.child.type !== VTreeType.VText)
        callBeforeDestroyedRecursive(c.child as VNode<T> | VComp<T> | VFrag<T>);
      break;
  }
}

export function diffAttrs<T>(c: VNode<T> | null, n: VNode<T>, context: DrawingContext<T>): void {
    diffProps(c ? c.props : {}, n.props, n.domRef, n.ns === 'svg', context);
    diffClass(c ? c.classList : null, n.classList, n.domRef, context);
    diffCss(c ? c.css : {}, n.css, n.domRef, context);
    diffEvents(c, n, context);
    diffChildren(c ? c.children : [], n.children, n.domRef, context);
    drawCanvas(n);
}

/* Diff main-thread event keys (name -> "componentId:staticKey") between the old
   and new VNode, emitting addEvent/removeEvent so the native runtime can build
   and update its per-node event registry. This is the single path for event
   keys: on creation (c === null) every key is emitted as an addEvent; on update
   only the keys that changed. Only the Lynx dual-thread runtime dispatches by
   key, so this is skipped entirely in web builds — there __BACKGROUND__ and
   __MAIN_THREAD__ are both undefined and events are handled via closures. */
function diffEvents<T>(c: VNode<T> | null, n: VNode<T>, context: DrawingContext<T>): void {
    if (!onBTS() && !onMTS()) return;
    // Direct-bind capability events: bind an element-level listener once, at
    // create. These are Lynx native component events that don't bubble to the
    // delegated mount listener, so they must be bound on the element itself.
    // The set is immutable for the element's lifetime, so there's no removal
    // path — a listener that outlives its handler is inert (the Config/VTree
    // no longer routes it anywhere).
    if (c === null && n.directEvents) {
        for (const name of n.directEvents) {
            context.addEvent(n.domRef, name, { capture: false, direct: true });
        }
    }
    for (const capture of [true, false]) {
        const cKeys = eventEntries(c, capture);
        const nKeys = eventEntries(n, capture);
        for (const name in cKeys) {
            if (!(name in nKeys)) context.removeEvent(n.domRef, name, capture);
        }
        for (const name in nKeys) {
            const nk = nKeys[name], ck = cKeys[name];
            if (!ck || !sameEventKey(nk, ck)) context.addEvent(n.domRef, name, nk);
        }
    }
}

export function diffClass<T> (c: Class, n: Class, domRef: T, context: DrawingContext<T>): void {
    /* base case */
    if (!c && !n) {
      return;
    }

    /* add-only case */
    if (!c) {
        for (const className of n) {
            context.addClass(className, domRef);
        }
        return;
    }

    /* remove-only case */
    if (!n) {
        for (const className of c) {
            context.removeClass(className, domRef);
        }
        return;
    }

    /* diff case */
    for (const className of c) {
        if (!(n.has(className))) {
            context.removeClass(className, domRef);
        }
    }

    for (const className of n) {
        if (!(c.has(className))) {
            context.addClass(className, domRef);
        }
    }
    return;
}

function diffProps<T extends Object>(cProps: Props, nProps: Props, node: T, isSvg: boolean, context: DrawingContext<T>): void {
  var newProp;
  // On the native (Lynx) runtime a "node" is an opaque element handle, not a DOM
  // node — assigning `node[key] = value` does nothing; properties must go through
  // setAttribute (__SetAttribute), which drives the element's native prop setters
  // (e.g. scroll-view's scroll-orientation / enable-scroll). The `key in node`
  // reflection branch is a browser-DOM optimization only.
  const native = onBTS() || onMTS();
  /* Is current prop in new prop list? */
  for (const c in cProps) {
    newProp = nProps[c];
    /* If current property no longer exists, remove it */
    if (newProp === undefined) {
      /* current key is not in node, remove it from DOM, if SVG, remove attribute */
      if (isSvg || native || !(c in node) || c === 'disabled') {
        context.removeAttribute(node, c);
      } else {
        context.setAttribute(node, c, '');
      }
    } else {
      /* Already on DOM from previous diff, continue */
      if (newProp === cProps[c] && c !== 'checked' && c !== 'value') continue;

      if (isSvg) {
        if (c === 'href') {
          context.setAttributeNS(node, 'http://www.w3.org/1999/xlink', 'href', newProp);
        } else {
          context.setAttribute(node, c, newProp);
        }
      } else if (!native && c in node && !(c === 'list' || c === 'form')) {
          node[c] = newProp;
      } else {
          context.setAttribute(node, c, newProp);
      }
    }
  }
  /* add remaining */
  for (const n in nProps) {
    /* Only add new properties, skip (continue) if they already exist in current property map */
    if (cProps && n in cProps) continue;
    newProp = nProps[n];
    if (isSvg) {
      if (n === 'href') {
        context.setAttributeNS(node, 'http://www.w3.org/1999/xlink', 'href', newProp);
      } else {
        context.setAttribute(node, n, newProp);
      }
    } else if (!native && n in node && !(n === 'list' || n === 'form')) {
      node[n] = nProps[n];
    } else {
      context.setAttribute(node, n, newProp);
    }
  }
}

function diffCss<T>(cCss: CSS, nCss: CSS, node: T, context: DrawingContext<T>): void {
  context.setInlineStyle(cCss, nCss, node);
}

function shouldSync<T> (cs: Array<VTree<T>>, ns: Array<VTree<T>>) {
    if (cs.length === 0 || ns.length === 0) return false;
    for (var i = 0; i < cs.length; i++) {
        if (cs[i].key === null || cs[i].key === undefined) {
            return false;
        }
    }
    for (var i = 0; i < ns.length; i++) {
        if (ns[i].key === null || ns[i].key === undefined) {
            return false;
        }
    }
    return true;
}

function diffChildren<T>(cs: Array<VTree<T>>, ns: Array<VTree<T>>, parent: T, context: DrawingContext<T>, endAnchor: T | null = null): void {
  if (shouldSync(cs,ns)) {
    syncChildren(cs, ns, parent, context, endAnchor);
  } else {
    for (let i = 0; i < Math.max(ns.length, cs.length); i++) {
      const c = cs[i], n = ns[i];
      if (!c && n) {
        // When growing a VFrag, use the stored endAnchor so new nodes land in
        // the right position (before the VFrag's following DOM sibling).
        if (endAnchor) {
          createElement(parent, OP.INSERT_BEFORE, endAnchor, n, context);
        } else {
          create(n, parent, context);
        }
      } else {
        diff(c, n, parent, context);
      }
    }
  }
}

/* Collect event-name -> EventKey for one phase of a node, keeping capture and
   bubble separate so the native delegator can route by phase in JS (and so a
   node carrying the same event in both phases doesn't collide). Empty for
   handlers with no staticKey (e.g. the browser/WASM runtime, which never
   populates it). */
function eventEntries<T>(c: VNode<T> | null, capture: boolean): Record<string,EventKey> {
  const out: Record<string,EventKey> = {};
  if (!c) return out;
  const phase = capture ? c.events.captures : c.events.bubbles;
  for (const name in phase) {
    const { staticKey, componentId, options } = phase[name];
    if (staticKey !== undefined && componentId !== undefined) {
      out[name] = { capture, staticKey, componentId, options };
    }
  }
  return out;
}

function sameEventKey(a: EventKey, b: EventKey): boolean {
  // `options` is optional on EventKey (direct-bind/addEvent patches may omit it),
  // so read through it defensively rather than dereferencing unconditionally.
  return a.staticKey === b.staticKey
      && a.componentId === b.componentId
      && a.options?.preventDefault === b.options?.preventDefault
      && a.options?.stopPropagation === b.options?.stopPropagation;
}

function populateDomRef<T>(c: VNode<T>, context: DrawingContext<T>): void {
  if (c.ns === 'svg') {
    c.domRef = context.createElementNS('http://www.w3.org/2000/svg', c.tag);
  } else if (c.ns === 'mathml') {
    c.domRef = context.createElementNS('http://www.w3.org/1998/Math/MathML', c.tag);
  } else {
    c.domRef = context.createElement(c.tag);
  }
}

/* used in hydrate.ts */
export function callCreated<T>(parent: T, n: VNode<T>, context: DrawingContext<T>): void {
   if (n.onCreated) n.onCreated(n.domRef);
}

function createElement<T>(parent : T, op: OP, replacing : T | null, n: VTree<T>, context: DrawingContext<T>): void {
  switch (n.type) {
    case VTreeType.VText:
      n.domRef = context.createTextNode(n.text);
      switch (op) {
        case OP.INSERT_BEFORE:
          context.insertBefore(parent, n.domRef, replacing);
          break;
        case OP.APPEND:
          context.appendChild(parent, n.domRef);
          break;
        case OP.REPLACE:
          context.replaceChild(parent, n.domRef, replacing);
          break;
      }
      break;
    case VTreeType.VFrag:
      // INSERT_BEFORE with null anchor degrades to appendChild, so this handles
      // OP.APPEND, OP.INSERT_BEFORE, and OP.REPLACE (remove old node after inserting).
      for (const child of n.children) {
        createElement(parent, OP.INSERT_BEFORE, replacing, child, context);
      }
      if (op === OP.REPLACE && replacing) {
        context.removeChild(parent, replacing);
      }
      break;
    case VTreeType.VComp:
      mountComponent(parent, op, replacing, n as VComp<T>, context);
      break;
    case VTreeType.VNode:
      if (n.onBeforeCreated) n.onBeforeCreated();
      populateDomRef(n, context);
      if (n.onCreated) n.onCreated(n.domRef);
      diffAttrs(null, n, context);
      switch (op) {
        case OP.INSERT_BEFORE:
          context.insertBefore(parent, n.domRef, replacing);
          break;
        case OP.APPEND:
          context.appendChild(parent, n.domRef);
          break;
        case OP.REPLACE:
          context.replaceChild(parent, n.domRef, replacing);
          break;
      }
      break;
  }
}

/* draw the canvas if you need to */
function drawCanvas<T> (c: VNode<T>) {
  if (c.tag === 'canvas' && c.draw)
    c.draw(c.domRef);
}

// unmount components
function unmountComponent<T>(c: VComp<T>): void {
  c.unmount(c.componentId);
}

// mounts vcomp by calling into Haskell side.
// unmount is handled with pre-destroy recursive hooks
function mountComponent<T>(parent: T, op : OP, replacing: T | null, n: VComp<T>, context: DrawingContext<T>): void {
  // 'mount()' should be executed synchronously, including its callback function argument.
  let mounted: Mount<T> = n.mount(parent); 
  // mount() gives us the VTree from the Haskell side
  n.componentId = mounted.componentId;
  n.child = mounted.componentTree;
  mounted.componentTree.parent = n;
  const componentDOMRef = getFirstDOMRef(mounted.componentTree);
  if (mounted.componentTree.type !== VTreeType.VComp) {
    if (op === OP.REPLACE && replacing) {
      if (!componentDOMRef) {
        context.removeChild(parent, replacing);
      } else if (mounted.componentTree.type === VTreeType.VFrag) {
        forEachDOMRef(mounted.componentTree, ref => context.insertBefore(parent, ref, replacing));
        context.removeChild(parent, replacing);
      } else {
        context.replaceChild(parent, componentDOMRef, replacing);
      }
    } else if (op === OP.INSERT_BEFORE) {
      if (replacing) {
        forEachDOMRef(mounted.componentTree, ref => context.insertBefore(parent, ref, replacing));
      } else {
        forEachDOMRef(mounted.componentTree, ref => context.appendChild(parent, ref));
      }
    }
    // OP.APPEND: mount() already appended in order
  }
}

// Creates nodes on virtual dom (vtext, vcomp, vnode)
function create<T>(n: VTree<T>, parent: T, context: DrawingContext<T>): void {
  createElement(parent, OP.APPEND, null, n, context);
}

/* First DOM node owned by os[i] or by a later child in os, else endAnchor.
   Children that own no DOM nodes (a VComp or VFrag that renders nothing) are
   skipped, as is os[skip] (the child about to be moved). syncChildren keeps os
   in DOM order as it goes, so this is where "before os[i]" is in the DOM. The
   vtree nextSibling links cannot be used for that: they still describe the
   order before the sync, and stop at the end of the list instead of at
   endAnchor. */
function firstRefFrom<T>(os: Array<VTree<T>>, i: number, skip: number, endAnchor: T | null): T | null {
  for (; i < os.length; i++) {
    if (i === skip) continue;
    const ref = getFirstDOMRef(os[i]);
    if (ref) return ref;
  }
  return endAnchor;
}

function insertBefore<T>(parent: T, n: VTree<T>, anchor: T | null, context: DrawingContext<T>): void {
  if (anchor) {
    forEachDOMRef(n, ref => context.insertBefore(parent, ref, anchor));
  } else {
    forEachDOMRef(n, ref => context.appendChild(parent, ref));
  }
}

function swapDOMRef<T>(oLast: VTree<T>, oFirst: VTree<T>, parent: T, context: DrawingContext<T>, afterLast: T | null, beforeFirst: T | null): void {
  // dmj: Optimization to use 'swapDOMRefs' if the two nodes being operated on are either VNode or VText.
  const oLastRef = getFirstDOMRef(oLast);
  const oFirstRef = getFirstDOMRef(oFirst);
  if (oLastRef && oFirstRef && (oLast.type === VTreeType.VNode || oLast.type === VTreeType.VText) && (oFirst.type === VTreeType.VNode || oFirst.type === VTreeType.VText)) {
    context.swapDOMRefs (oLastRef, oFirstRef, parent);
    return;
  }
  // Snapshot where oLast currently ends (before we move anything)
  const lastRef = getLastDOMRef(oLast);
  const tmp = lastRef
    ? (lastRef as unknown as Node).nextSibling as unknown as T | null
    : afterLast;
  const anchor = oFirstRef ?? beforeFirst;
  // Move all of oLast before oFirst's first node
  if (anchor) {
    forEachDOMRef(oLast, ref => context.insertBefore(parent, ref, anchor));
  } else {
    forEachDOMRef(oLast, ref => context.appendChild(parent, ref));
  }
  // Move all of oFirst to where oLast used to end
  if (tmp) {
    forEachDOMRef(oFirst, ref => context.insertBefore(parent, ref, tmp));
  } else {
    forEachDOMRef(oFirst, ref => context.appendChild(parent, ref));
  }
}

/* Child reconciliation algorithm, inspired by kivi and Bobril */
function syncChildren<T>(os: Array<VTree<T>>, ns: Array<VTree<T>>, parent: T, context: DrawingContext<T>, endAnchor: T | null = null): void {
  var oldFirstIndex: number = 0,
    newFirstIndex: number = 0,
    oldLastIndex: number = os.length - 1,
    newLastIndex: number = ns.length - 1,
    tmp: number,
    nFirst: VTree<T>,
    nLast: VTree<T>,
    oLast: VTree<T>,
    oFirst: VTree<T>,
    found: boolean,
    node: VTree<T>;
  for (;;) {
    /* check base case, first > last for both new and old
              [ ] -- old children empty (fully-swapped)
              [ ] -- new children empty (fully-swapped)
              */
    if (newFirstIndex > newLastIndex && oldFirstIndex > oldLastIndex) {
      break;
    }
    /* Initialize */
    nFirst = ns[newFirstIndex];
    nLast = ns[newLastIndex];
    oFirst = os[oldFirstIndex];
    oLast = os[oldLastIndex];
    /* No more old nodes, create and insert all remaining nodes
               -> [ ] <- old children
               -> [ a b c ] <- new children
               */
    if (oldFirstIndex > oldLastIndex) {
      // Back-processed nodes (oFirst) are already in their correct DOM positions
      // and must take priority as the insertion anchor over endAnchor. endAnchor
      // is only the right fallback when the old list was truly empty (no oFirst).
      const anchor = firstRefFrom(os, oldFirstIndex, -1, endAnchor);
      if (anchor) {
        createElement(parent, OP.INSERT_BEFORE, anchor, nFirst, context);
      } else {
        create(nFirst, parent, context);
      }
      os.splice(oldFirstIndex, 0, nFirst);
      oldFirstIndex++;
      oldLastIndex++;
      newFirstIndex++;
    } /* No more new nodes, delete all remaining nodes in old list
         -> [ a b c ] <- old children
         -> [ ] <- new children
      */
    else if (newFirstIndex > newLastIndex) {
      tmp = oldLastIndex;
      while (oldLastIndex >= oldFirstIndex) {
        destroy(os[oldLastIndex--], parent, context);
      }
      os.splice(oldFirstIndex, tmp - oldFirstIndex + 1);
      break;
    }

    else if (oFirst.key === nFirst.key) {
      /* happy path, everything aligns, we continue
         -> oldFirstIndex -> [ a b c ] <- oldLastIndex
         -> newFirstIndex -> [ a b c ] <- newLastIndex
         check if nFirst and oFirst align, if so, check nLast and oLast
      */
      diff(os[oldFirstIndex++], ns[newFirstIndex++], parent, context);
    }
    else if (oLast.key === nLast.key) {
        diff(os[oldLastIndex], ns[newLastIndex], parent, context);
        /* diff may have replaced the node (same key, different tag or type); keep
           the live one in os, it can become the insertion anchor below */
        os[oldLastIndex--] = ns[newLastIndex--];
    } /* flip-flop case, nodes have been swapped, in some way or another
               both could have been swapped.
               -> [ a b c ] <- old children
               -> [ c b a ] <- new children
      */
     else if (oFirst.key === nLast.key && nFirst.key === oLast.key) {
      swapDOMRef(oLast, oFirst, parent, context,
        firstRefFrom(os, oldLastIndex + 1, -1, endAnchor),
        firstRefFrom(os, oldFirstIndex + 1, oldLastIndex, endAnchor));
      swap<VTree<T>>(os, oldFirstIndex, oldLastIndex);
      diff(os[oldFirstIndex++], ns[newFirstIndex++], parent, context);
      diff(os[oldLastIndex], ns[newLastIndex], parent, context);
      /* keep the live node in os, as above */
      os[oldLastIndex--] = ns[newLastIndex--];
    } /* Or just one could be swapped (d's align here)
        This is top left and bottom right match case.
        We move d to end of list, mutate old vdom to reflect the change
        We then continue without affecting indexes, hoping to land in a better case
        -> [ d a b ] <- old children
        -> [ a b d ] <- new children
        becomes
        -> [ a b d ] <- old children
        -> [ a b d ] <- new children
        and now we happy path */
    else if (oFirst.key === nLast.key) {
      /* insertAfter */
      const lastRef = getLastDOMRef(oLast);
      const afterOLast = lastRef
        ? (lastRef as unknown as Node).nextSibling as unknown as T | null
        : firstRefFrom(os, oldLastIndex + 1, -1, endAnchor);
      if (afterOLast) {
        forEachDOMRef(oFirst, ref => context.insertBefore(parent, ref, afterOLast));
      } else {
        forEachDOMRef(oFirst, ref => context.appendChild(parent, ref));
      }
      /* swap positions in old vdom */
      os.splice(oldLastIndex, 0, os.splice(oldFirstIndex, 1)[0]);
      diff(os[oldLastIndex], ns[newLastIndex], parent, context);
      /* keep the live node in os, as above */
      os[oldLastIndex--] = ns[newLastIndex--];
    } /* This is top right and bottom lefts match case.
         We move d to end of list, mutate old vdom to reflect the change
         -> [ b a d ] <- old children
         -> [ d b a ] <- new children
         becomes
         -> [ d b a ] <- old children
         -> [ d b a ] <- new children
         and now we happy path */
    else if (oLast.key === nFirst.key) {
      /* insertAfter */
      insertBefore(parent, oLast, firstRefFrom(os, oldFirstIndex, oldLastIndex, endAnchor), context);
      /* swap positions in old vdom */
      os.splice(oldFirstIndex, 0, os.splice(oldLastIndex, 1)[0]);
      diff(os[oldFirstIndex++], nFirst, parent, context);
      newFirstIndex++;
    } /* The 'you're screwed' case, nothing aligns, pull the ripcord,
        do something more fancy. This can happen when the list is sorted, for example.
        -> [ a e c ] <- old children
        -> [ b e d ] <- new children
     */
    else {
      /* final case, perform linear search to check
          if new key exists in old map, decide what to do from there
       */
      found = false;
      tmp = oldFirstIndex;
      while (tmp <= oldLastIndex) {
        if (os[tmp].key === nFirst.key) {
          found = true;
          node = os[tmp];
          break;
        }
        tmp++;
      }
      /* If new key was found in old map this means it was moved, hypothetically as below
         -> [ a e b c ] <- old children
         -> [ b e a j ] <- new children
              ^
         In the above case 'b' has been moved, so we need to insert 'b' before
         'a' in both vDOM and DOM. We also increase oldFirstIndex and newFirstIndex.
         This results in new list below w/ updated index position
          -> [ b a e c ] <- old children
          -> [ b e a j ] <- new children
                   ^
      */
      if (found) {
        /* Move item to correct position */
        os.splice(oldFirstIndex, 0, os.splice(tmp, 1)[0]);
        /* optionally perform `diff` here */
        diff(os[oldFirstIndex++], nFirst, parent, context);
        /* Swap DOM references */
        insertBefore(parent, node, firstRefFrom(os, oldFirstIndex, -1, endAnchor), context);
        /* increment counters */
        newFirstIndex++;
      } /* If new key was *not* found in the old map this means it must now be created, example below
        -> [ a e d c ] <- old children
        -> [ b e a j ] <- new children
             ^
        In the above case 'b' does not exist in the old map, so we create a new element and DOM reference.
        We then insertBefore in both vDOM and DOM.

        -> [ b a e d c ] <- old children
        -> [ b e a j   ] <- new children
             ^
        */ else {
            const anchor = firstRefFrom(os, oldFirstIndex, -1, endAnchor);
            if (anchor) {
              createElement(parent, OP.INSERT_BEFORE, anchor, nFirst, context);
            } else {
              create(nFirst, parent, context);
            }
            os.splice(oldFirstIndex++, 0, nFirst);
            newFirstIndex++;
            oldLastIndex++;
      }
    }
  }
}

function swap<T>(os: Array<T>, l: number, r: number): void {
  const k = os[l];
  os[l] = os[r];
  os[r] = k;
}
