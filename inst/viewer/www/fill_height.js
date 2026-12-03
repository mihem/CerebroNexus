/* ==========================================================================
   Fill-to-viewport height, measured live.

   The systematic answer to "the plot is sometimes too short, sometimes taller
   than the screen." Every viz page has the same shape — sidebar | params | plot
   — but each output used to hardcode its own height: a fixed `640px` (ignores
   the viewport entirely) or `calc(100vh - <N>px)` where N is a hand-measured
   guess at the chrome above the plot. Both break the moment a margin, a title,
   a tab strip or a legend changes: the guess is now wrong and the plot either
   overflows or leaves a dead band.

   The robust height is not a constant. It is:

       height = viewport - (top of this element) - (bottom breathing room)

   `top of this element` is the unscrolled layout position inside the app's
   scrollport: the live sum of everything above it (top bar, box title, tab
   strip, a wrapping legend). Nothing is hardcoded, so changing any spacing
   above the plot re-measures on the next frame and the height corrects itself.
   Elements opt in with the `cerebro-fill` class.

   Opt in from R:

       div(class = "cerebro-fill", <the output at height = "100%">)

   custom.css makes `.cerebro-fill` a flex column whose child fills it, so the
   output (and any spinner wrapper between) inherits the measured height.
   ========================================================================== */
(function () {
  "use strict";

  var FILL_CLASS = "cerebro-fill";
  /* A small safety margin only. The real bottom breathing room comes from
     contentBelow(), which measures the remaining section content and the
     content-wrapper's padding-bottom. This is just a couple of pixels of slack
     so sub-pixel rounding can never tip the page into a scrollbar. */
  var BOTTOM_GAP = 4;
  /* Never collapse below this, however cramped the viewport: a plot shorter than
     this is useless, better to let the page scroll. */
  var MIN_HEIGHT = 240;

  /* height = viewport - element.top - contentBelow - gap, floored, clamped.
     Pure: measurements in, pixels out. `contentBelow` is everything that must
     stay visible under this element (a details panel, a note, a download row)
     plus the card's own bottom padding, so the WHOLE card fits the viewport
     rather than the plot filling it and shoving the rest off-screen. */
  function targetHeight(viewportHeight, elementTop, contentBelow, gap, minimum) {
    return Math.max(
      minimum,
      Math.floor(viewportHeight - elementTop - contentBelow - gap)
    );
  }

  function px(value) {
    var n = parseFloat(value);
    return isFinite(n) ? n : 0;
  }

  function isVisible(el) {
    return Boolean(el && el.getClientRects().length > 0);
  }

  /* Anchor the fill to its unscrolled position inside the app's scrollport.
     getBoundingClientRect().top alone moves upward as the user scrolls; feeding
     that moving value back into the height makes the plot grow by exactly the
     scroll delta and permanently keeps the following panels below the viewport. */
  function layoutTop(el) {
    var rect = el.getBoundingClientRect();
    var scrollport = el.closest(".content-wrapper");
    if (!scrollport || typeof scrollport.getBoundingClientRect !== "function") {
      return rect.top;
    }
    return rect.top - scrollport.getBoundingClientRect().top +
      (scrollport.scrollTop || 0);
  }

  /* Observe only the layout chain that can move or resize this fill. Stopping
     at section.content deliberately excludes body/html: observing the whole
     document makes unrelated Shiny output changes schedule every plot. */
  function layoutTargets(el) {
    var targets = [];
    var node = el;
    while (
      node &&
      node !== document.body &&
      node !== document.documentElement
    ) {
      targets.push(node);
      if (node.classList && node.classList.contains("content")) {
        break;
      }
      node = node.parentElement;
    }
    return targets;
  }

  /* Measure the content that remains after the fill inside section.content;
     its parent content-wrapper is the actual scroll container. This replaces
     a deep sibling walk with one invariant:

       remaining = content.scrollHeight - fill bottom within content

     If the fill grows by 100 px, both scrollHeight and its bottom grow by 100,
     so the result stays stable. The wrapper's bottom padding lives outside the
     section.content scroll height and is therefore added once. */
  function contentBelow(el, wrapperPaddingCache) {
    /* Measure within the fill's OWN plot column (.cerebro-viz-col) when it has
       one, so a TALLER sibling column — a long parameter / legend / evidence
       panel beside the plot — cannot inflate `remaining` and squeeze the fill to
       its minimum. `content.scrollHeight` is the height of the tallest column, so
       using it lets a tall left column shrink the plot on the right. Fall back to
       section.content for any fill that is not inside a plot column (behaviour
       unchanged there). For a well-behaved page whose plot column is the tallest,
       both frames give the same result. On Gene expression the plot's own
       column is .cn-insp-main: an inspector beside it (or under it,
       in a narrow window) is not content below the plot. */
    var content = el.closest(".content");
    var frame = el.closest(".cn-insp-main, .cerebro-viz-col");
    if (!frame) {
      frame = content;
    }
    if (!frame || typeof frame.getBoundingClientRect !== "function") {
      return 0;
    }
    var wrapper = content && content.closest(".content-wrapper");
    var frameRect = frame.getBoundingClientRect();
    var fillRect = el.getBoundingClientRect();
    var fillBottom = fillRect.bottom - frameRect.top + (frame.scrollTop || 0);
    var remaining = Math.max(0, (frame.scrollHeight || 0) - fillBottom);
    var wrapperPadding = 0;
    if (wrapper) {
      if (wrapperPaddingCache && wrapperPaddingCache.has(wrapper)) {
        wrapperPadding = wrapperPaddingCache.get(wrapper);
      } else {
        wrapperPadding = px(window.getComputedStyle(wrapper).paddingBottom);
        if (wrapperPaddingCache) {
          wrapperPaddingCache.set(wrapper, wrapperPadding);
        }
      }
    }
    return remaining + wrapperPadding;
  }

  function measureOne(el, viewportHeight, wrapperPaddingCache) {
    if (!el || typeof viewportHeight !== "number") {
      return null;
    }
    /* A hidden element (for example, one inside an inactive tab) has no client
       rectangles. Skip it until layout resumes; the observers below re-fire
       when the tab becomes visible. This also handles hidden elements whose
       stale bounding box does not happen to start at zero. */
    if (!isVisible(el)) {
      return null;
    }
    var top = layoutTop(el);
    var h = targetHeight(
      viewportHeight,
      top,
      contentBelow(el, wrapperPaddingCache),
      BOTTOM_GAP,
      MIN_HEIGHT
    );
    return { el: el, h: h };
  }

  function applyOne(entry) {
    var el = entry.el;
    var h = entry.h;
    var needConfirm = false;
    /* Idempotent: only write when the value actually changed. This is what keeps
       the ResizeObserver below from looping — resizing this element changes the
       page height, which fires the observer, which recomputes the SAME height
       (our own top did not move), so the guard stops here instead of ping-pong. */
    if (el.__cerebroFillH !== h) {
      el.__cerebroFillH = h;
      el.style.height = h + "px";
    }
    /* Reveal only once the measured height has SETTLED — two consecutive frames
       computing the same height. The first measurement after an output arrives
       is not final: a spinner swaps for the real output, sibling content lays
       out, a widget reports its size a frame later, and each nudges contentBelow
       (hence the target height). Revealing on the first measurement would show
       one height and then correct to another — the "short-then-tall" flash. This
       is the same two-equal-frames discipline cell_views.js uses
       (shouldRevealProjection); generalised here so plain fills reveal the same
       way. When not yet settled, record this height and force a confirming frame
       so a re-measure is guaranteed even without an external trigger. */
    if (!el.classList.contains("is-filled")) {
      if (shouldReveal(el.__cerebroSettledH, h)) {
        el.classList.add("is-filled");
      } else {
        el.__cerebroSettledH = h;
        needConfirm = true;
      }
    }
    return needConfirm;
  }

  /* Pure: reveal once a measurement equals the previous one. Undefined previous
     (first ever measurement) is never a match, so reveal always waits for a
     confirming frame. */
  function shouldReveal(previousHeight, height) {
    return previousHeight === height;
  }

  var ro = null;
  var observedTargets = new window.WeakSet();

  function observeLayout(el) {
    var targets = layoutTargets(el);
    for (var i = 0; i < targets.length; i++) {
      if (!observedTargets.has(targets[i])) {
        ro.observe(targets[i]);
        observedTargets.add(targets[i]);
      }
    }
  }

  /* Batch all DOM geometry reads before all style/class writes so multiple
     visible .cerebro-fill containers trigger one layout instead of N forced
     synchronous reflows. */
  function sizeAll() {
    var els = document.getElementsByClassName(FILL_CLASS);
    var viewportHeight = window.innerHeight;
    var wrapperPaddingCache = typeof window.Map === "function" ? new window.Map() : null;
    var plan = [];
    for (var i = 0; i < els.length; i++) {
      observeLayout(els[i]);
      var entry = measureOne(els[i], viewportHeight, wrapperPaddingCache);
      if (entry) {
        plan.push(entry);
      }
    }
    var needConfirm = false;
    for (var j = 0; j < plan.length; j++) {
      if (applyOne(plan[j])) {
        needConfirm = true;
      }
    }
    if (needConfirm) {
      scheduleSize();
    }
  }

  /* Coalesce bursts of triggers into one measurement per frame. */
  var pending = false;
  function scheduleSize() {
    if (pending) {
      return;
    }
    pending = true;
    window.requestAnimationFrame(function () {
      pending = false;
      sizeAll();
    });
  }

  window.addEventListener("resize", scheduleSize);

  /* Chrome above the plot can change height WITHOUT a window resize — a legend
     wraps to another row, a caveat banner appears, the tab strip changes. Watch
     the fill's content ancestry so those local changes re-measure it without
     making unrelated changes elsewhere in the app schedule every plot. */
  ro = new window.ResizeObserver(scheduleSize);

  /* Shiny re-renders outputs and swaps tab panes after the initial paint, so a
     fill element can arrive (or become visible) well after load. Re-measure when
     Shiny reports a value and when a Bootstrap tab is shown. */
  document.addEventListener("shiny:value", scheduleSize);
  document.addEventListener("shiny:connected", scheduleSize);
  if (window.jQuery) {
    window.jQuery(document).on(
      "shown.bs.tab shiny:visualchange",
      scheduleSize
    );
  }

  document.addEventListener("DOMContentLoaded", scheduleSize);
  scheduleSize();

})();
