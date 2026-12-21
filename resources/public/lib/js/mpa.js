// Browser behaviour of the /next pages, as Datastar actions: an attribute calls one as @name(),
// see actions below. A data-* attribute holds $signals and @actions, with a line of glue at most.
// An action reads and sets a signal as $.name. A request whose data comes from Clojure is built
// there, with ds/post, and reaches an action as a function to call, see ds/callbacks.
//
// window.nr has only what runs outside Datastar: init in <head>, register when Datastar loads, and
// sounds for the server's scripts.
window.nr = (() => {
  let settings;

  // Page zoom: the device's zoom, a fraction, kept in localStorage and applied to <html>.

  const zoomOf = () => {
    const z = parseFloat(localStorage.getItem('zoom'));
    return z >= settings.zoomMin && z <= settings.zoomMax ? z : settings.zoomDefault;
  };

  const applyZoom = (z) => {
    const { style, classList } = document.documentElement;
    if (z === settings.zoomDefault) {
      style.zoom = '';
      style.removeProperty('--app-zoom');
      classList.remove('app-zoomed');
    } else {
      style.zoom = String(z);
      style.setProperty('--app-zoom', String(z));
      classList.add('app-zoomed');
    }
  };

  const setZoom = (z) => {
    z = Math.min(settings.zoomMax, Math.max(settings.zoomMin, Math.round(z * 100) / 100));
    localStorage.setItem('zoom', String(z));
    applyZoom(z);
    zoom.controls();
  };

  const zoom = {
    // Shows the zoom in #zoom-controls.
    controls() {
      const [out, reset, into] = document.querySelectorAll('#zoom-controls a');
      if (!into) return;
      const z = zoomOf();
      reset.textContent = Math.round(z * 100) + '%';
      out.classList.toggle('disabled', z <= settings.zoomMin);
      into.classList.toggle('disabled', z >= settings.zoomMax);
    },
    // A click on the zoom out (dir -1) or zoom in (dir 1) control el.
    step(el, dir) {
      if (!el.classList.contains('disabled')) setZoom(zoomOf() + dir * settings.zoomStep);
    },
    reset() {
      setZoom(settings.zoomDefault);
    },
  };

  // Card zoom: the card shown in the right pane. Only the last zoom asked for shows.

  let zoomRequest;

  const cardZoom = {
    // Call when asking for a zoom. Returns the options of its request, which ends the one before.
    start() {
      zoomRequest?.abort();
      zoomRequest = new AbortController();
      document.querySelector('.card-zoom').classList.add('fade');
      document.querySelector('.right-pane > .implementation')?.remove();
      return { requestCancellation: zoomRequest, retry: 'never' };
    },
    // The card title under the mouse, as the SPA's card-preview-mouse-over finds it.
    title: ({ target }) =>
      target.dataset?.cardTitle || (target.tagName === 'BUTTON' && target.firstChild?.dataset?.cardTitle),
    clear() {
      zoomRequest?.abort();
      const el = document.querySelector('.card-zoom');
      el.classList.remove('fade');
      el.replaceChildren();
      document.querySelector('.right-pane > .implementation')?.remove();
    },
  };

  // Right pane: its size, and the drag of a resize handle.

  let drag, lastDown = -Infinity;

  const clamp = (lo, hi, x) => Math.max(lo, Math.min(hi, x));

  const pane = {
    // Sizes the pane as nr.gameboard.pane-size's resize-card-zoom does. The card zoom ignores
    // morphs, so a size change has to come through here.
    size(width, top) {
      const maxWidth = width - 5, maxHeight = top - 10;
      const [zoomWidth, zoomHeight] = maxHeight / maxWidth > 418 / 300
        ? [maxWidth, Math.trunc(maxWidth * 418 / 300)]
        : [Math.trunc(maxHeight * 300 / 418), maxHeight];
      Object.assign(document.querySelector('.card-zoom').style, { width: zoomWidth + 'px', height: zoomHeight + 'px' });
      document.querySelector('.right-pane').style.width = width + 'px';
      Object.assign(document.querySelector('.content-pane').style,
        { left: '0', top: top + 'px', height: 'auto', width: width + 'px' });
    },
    // A press on the resize handle el. Starts a drag, unless it's the second press of a double
    // press: then it returns true.
    down(evt, el) {
      evt.preventDefault();
      const twice = evt.timeStamp - lastDown < 350;
      lastDown = evt.timeStamp;
      if (twice) return true;
      el.setPointerCapture(evt.pointerId);
      const { width, top } = document.querySelector('.content-pane').style;
      drag = { x: evt.clientX, y: evt.clientY, width: parseFloat(width), top: parseFloat(top) };
      return false;
    },
    // dir is the handle's: w, n or nw.
    move(evt, dir) {
      if (!drag) return;
      drag.size = [
        dir.includes('w') ? clamp(100, window.innerWidth - 300, drag.width - (evt.clientX - drag.x)) : drag.width,
        dir.includes('n') ? clamp(0, window.innerHeight - 100, drag.top + (evt.clientY - drag.y)) : drag.top,
      ];
      pane.size(...drag.size);
    },
    // Ends the drag, and clears the card zoom shown for it. Returns the size it left, [width, top],
    // if it moved.
    up() {
      if (!drag) return;
      const { size } = drag;
      drag = null;
      cardZoom.clear();
      return size;
    },
  };

  // Game timer: the SPA's time-remaining and match-duration. A click on it hides or shows it.

  let timerHidden = false, timerHtml;

  const timer = {
    // Shows in el the time left to end, or the time since start, both in ms. minutes and seconds
    // are the HTML of the labels after each number.
    tick(el, { start, end, minutes, seconds }) {
      const t = Math.floor((end ? end - Date.now() : Date.now() - start) / 1000);
      const m = Math.abs(Math.trunc(t / 60)), s = Math.abs(t) % 60;
      const colour = !end ? '' : t <= 0 ? ' danger' : m <= 2 ? ' red' : m <= 5 ? ' yellow' : '';
      timerHtml = `<span class="float-center timer${colour}">${end && t <= 0 ? '-' : ''}${m}${minutes}${s}${seconds}</span>`;
      el.innerHTML = timerHidden ? '' : timerHtml;
    },
    // el is the timer or its plus-minus sign.
    toggle(el) {
      const sign = el.closest('.timestamp').querySelector('.pm');
      const time = sign.nextElementSibling;
      timerHtml ??= time.innerHTML;
      timerHidden = !timerHidden;
      sign.textContent = timerHidden ? '+' : '-';
      time.innerHTML = timerHidden ? '' : timerHtml;
    },
  };

  // Shows the instant in el's data-i18n-param-timestamp as the browser's local time.
  const localTime = (el) => {
    const instant = el.dataset.i18nParamTimestamp;
    const time = new Date(instant).toLocaleTimeString();
    el.textContent = el.textContent.replace(instant, time);
    el.dataset.i18nParamTimestamp = time;
  };

  // Hides the card image el while it doesn't load, so the card's name under it shows.
  const cardImg = (el) => {
    const hide = () => { el.style.display = 'none'; };
    el.addEventListener('error', hide);
    el.addEventListener('load', () => el.style.display === 'none' && el.removeAttribute('style'));
    if (el.complete && !el.naturalWidth) hide();
  };

  // A log line's time, in the browser's time zone, as the SPA shows it.
  const logTime = (ms) => '[' + new Date(ms).toLocaleTimeString().replace(/\s\w*/g, '') + ']';

  // The SPA's scroll-timeline: keeps the replay timeline el's active step in its middle.
  const timeline = (el) => {
    const center = () => {
      const step = el.querySelector('.active-step');
      if (!step) return;
      const s = step.getBoundingClientRect();
      const t = el.getBoundingClientRect();
      el.scrollLeft -= (t.left + t.width / 2) - (s.left + s.width / 2);
    };
    center();
    new MutationObserver(center).observe(el, { subtree: true, attributes: true, attributeFilter: ['class'] });
  };

  // Clicks el on Enter down or Space up, as a button does. The click has the key's shift.
  const keyClick = (evt, el) => {
    if (evt.key === (evt.type === 'keydown' ? 'Enter' : ' ')) {
      el.dispatchEvent(new MouseEvent('click', { shiftKey: evt.shiftKey }));
    }
  };

  // Sounds.
  const sounds = {
    // Plays the sounds named, as nr.sounds' play-sfx does. volume is 0 to 1.
    play(names, volume) {
      const ext = new Audio().canPlayType('audio/ogg') ? '.ogg' : '.mp3';
      for (const name of names) {
        const audio = new Audio('/sound/' + name + ext);
        audio.volume = volume;
        audio.play().catch(() => {});
      }
    },
  };

  // The id of the last game sound that the page had, as nr.sounds' sfx-last-played.
  let lastSfx;
  // Plays the game's queued sounds, each [id, name], that are after the last one the page had, up
  // to one with no name. current is the id of the last one. The first board of a page plays none:
  // its sounds are old.
  const gameSounds = (current, queued, volume) => {
    if (lastSfx != null) {
      const fresh = queued.filter(([id]) => id > lastSfx).map(([, name]) => name);
      const end = fresh.indexOf(null);
      sounds.play(end < 0 ? fresh : fresh.slice(0, end), volume);
    }
    lastSfx = current;
  };

  // Lists that follow: they stay at their end while content is added, unless the user scrolled
  // up. A list has a signal that says whether it's at its end, pinned, and can have one that counts
  // the items added while it's not, unseen.
  const following = new WeakMap();

  const follow = {
    start(el, pinned, unseen) {
      following.set(el, { pinned, unseen });
      el.scrollTop = el.scrollHeight;
      el.addEventListener('scroll', () => {
        $[pinned] = el.scrollHeight - el.scrollTop - el.clientHeight < 15;
        if (unseen && $[pinned]) $[unseen] = 0;
      });
      new MutationObserver((mutations) => {
        if ($[pinned]) el.scrollTop = el.scrollHeight;
        else if (unseen) $[unseen] += mutations.reduce((n, m) => n + (m.target === el ? m.addedNodes.length : 0), 0);
      }).observe(el, { childList: true, subtree: true });
    },
    toEnd(el) {
      const { pinned, unseen } = following.get(el);
      $[pinned] = true;
      if (unseen) $[unseen] = 0;
      el.scrollTop = el.scrollHeight;
    },
  };

  // The board's keys, as the SPA's handle-key-down and handle-key-up.

  const chatInput = () => document.getElementById('log-text-input');
  const typing = () => document.activeElement.type === 'text';
  const focusable = () =>
    document.activeElement.type != null || document.activeElement.getAttribute('tabindex') != null;
  // What a number key picks: an item of the open card menu, else a button of the button pane. 1 is
  // the first and 0 the tenth.
  const numbered = (key, menu) =>
    [...((document.querySelector('.active-menu') || document.querySelector('.button-pane'))
      ?.getElementsByTagName(menu ? 'li' : 'button') ?? [])][(+key + 9) % 10];

  const boardKeys = {
    // to.closeMenu is there while a card menu is open.
    down(evt, to) {
      const number = /^[0-9]$/.test(evt.key);
      if (evt.key === 'Escape') {
        document.activeElement.blur();
        to.closeMenu?.();
      }
      if (evt.key === 'Enter' && !focusable()) {
        chatInput()?.focus();
        evt.preventDefault();
      }
      if (evt.key === '/' && !typing() && chatInput()) {
        chatInput().focus();
        chatInput().value = '';
        $._chat = '';
      }
      if (number && !typing()) numbered(evt.key, to.closeMenu)?.focus();
    },
    // to.space is there when Space does something.
    up(evt, to) {
      const number = /^[0-9]$/.test(evt.key);
      if (evt.key === ' ' && !typing() && !focusable()) to.space?.();
      if (evt.key === 'Alt' && !typing()) evt.preventDefault();
      if (number && !typing() && numbered(evt.key, to.closeMenu) === document.activeElement) {
        document.activeElement.click();
        document.activeElement.blur();
      }
    },
  };

  // The game chat's completions: commands, and the messages of the message menu. $_chatHi is the
  // one highlighted, and $_chat the chat input's text.
  const completions = {
    // Chooses the completion li. A message is sent. A command goes to the chat input, and is sent
    // too when sendNow, else the completions close.
    choose(li, to, sendNow, focus) {
      $._chatHi = -1;
      if (li.dataset.message != null) {
        $._logPinned = true;
        to.sayMessage(li.dataset.message);
      } else {
        $._chat = li.dataset.completion + ' ';
        if (sendNow) to.say();
        else {
          to.clear();
          if (focus) chatInput().focus();
        }
      }
    },
    // The SPA's completions-key-down-handler.
    keys(evt, to) {
      const items = document.querySelectorAll('.log-text-input .command-match');
      const n = items.length;
      if (n && evt.key === 'ArrowDown') {
        evt.preventDefault();
        $._chatHi = $._chatHi < 0 ? 0 : ($._chatHi + 1) % n;
      }
      if (n && evt.key === 'ArrowUp' && $._chatHi >= 0) {
        evt.preventDefault();
        $._chatHi = ($._chatHi + n - 1) % n;
      }
      const choice = n && ['Enter', ' ', 'ArrowRight', 'Tab'].includes(evt.key) && (n === 1 || $._chatHi >= 0);
      const li = choice ? items[n === 1 ? 0 : $._chatHi] : null;
      if (!li) return;
      evt.preventDefault();
      if (li.dataset.message != null && evt.key !== 'Enter') return;
      completions.choose(li, to, evt.key === 'Enter' && li.dataset.autosend != null, false);
    },
  };

  // The card title prompt: its input, and the completions under it. $_titleHi is the one
  // highlighted.
  const title = {
    // Puts the completion li in the input.
    fill(li, to) {
      const input = document.getElementById('card-title');
      input.value = li.dataset.completion;
      $._titleHi = -1;
      to.clear();
      input.focus();
    },
    // to.submit is there for a player.
    keys(evt, to) {
      const items = document.querySelectorAll('.card-title-select .command-match');
      const n = items.length, hi = $._titleHi;
      const li = hi >= 0 ? items[hi] : n === 1 ? items[0] : null;
      if (evt.key === 'ArrowDown' && n) {
        evt.preventDefault();
        $._titleHi = hi < 0 ? 0 : (hi + 1) % n;
      }
      if (evt.key === 'ArrowUp' && n) {
        evt.preventDefault();
        $._titleHi = hi < 0 ? n - 1 : (hi + n - 1) % n;
      }
      if (['Tab', 'ArrowRight'].includes(evt.key) && li) {
        evt.preventDefault();
        title.fill(li, to);
      }
      if (evt.key === 'Enter') {
        evt.preventDefault();
        evt.stopPropagation();
        if (li) title.fill(li, to);
        if (hi < 0) to.submit?.();
      }
      if (evt.key === 'Escape') to.clear();
    },
  };

  // Counts down in el to end, a time in ms, as the SPA's tournament countdown does.
  const countdown = (el, end) => {
    const id = setInterval(() => {
      if (!el.isConnected) return clearInterval(id);
      const s = Math.trunc((end - Date.now()) / 1000), m = Math.trunc(s / 60);
      el.textContent = m + ' minutes and ' + Math.abs(s % 60) + ' seconds remaining until the round ends';
      el.style.color = m <= 0 ? 'red' : '';
    }, 1000);
  };

  // Toasts, like the SPA's toastr ones. A toast that says the same as the last one shown doesn't
  // show, until none is left.
  let lastToast;
  const toast = {
    // Fades the toast el in, and out after its data-time-out, 3000 ms by default and 0 to stay.
    // Hovering it keeps it, and it goes 1 second after, or its time out when it has one.
    show(el) {
      const message = el.querySelector('.toast-message')?.innerHTML;
      if (message === lastToast) return el.remove();
      lastToast = message;
      const timeOut = el.dataset.timeOut == null ? 3000 : +el.dataset.timeOut;
      const extendedTimeOut = el.dataset.timeOut == null ? 1000 : timeOut;
      const fadeIn = () => el.animate({ opacity: [0, getComputedStyle(el).opacity] }, 300);
      let timer = timeOut > 0 && setTimeout(() => toast.hide(el), timeOut);
      fadeIn();
      el.addEventListener('mouseenter', () => {
        clearTimeout(timer);
        if (el.hiding) {
          el.hiding.cancel();
          el.hiding = null;
          fadeIn();
        }
      });
      el.addEventListener('mouseleave', () => {
        if (timeOut > 0 || extendedTimeOut > 0) timer = setTimeout(() => toast.hide(el), extendedTimeOut);
      });
    },
    hide(el) {
      if (el.hiding) return;
      el.hiding = el.animate({ opacity: [getComputedStyle(el).opacity, 0] }, 1000);
      el.hiding.finished.then(() => {
        el.remove();
        if (!document.querySelector('#toast-container .toast')) lastToast = undefined;
      }, () => {});
    },
  };

  // Datastar's module and its signals, set by register.
  let datastar, $;

  // The options of a request that changes something.
  const csrf = () => ({ headers: { 'X-CSRF-Token': document.getElementById('sente-csrf-token').dataset.csrfToken } });

  // The body Datastar sends by itself, the signals whose names don't start with _, and edn if any.
  const body = (edn) => {
    datastar.startPeeking();
    const signals = datastar.filtered({ exclude: /(^|\.)_/ });
    datastar.stopPeeking();
    return { ...signals, a: edn };
  };

  // Requests. edn is EDN text, which the handler reads with ds/data: a POST has it in its body, so
  // that it can be long, and a GET in its URL.
  const send = (ctx, path, edn) => datastar.actions.post(ctx, path, { ...csrf(), payload: body(edn) });
  const sendForm = (ctx, path) => datastar.actions.post(ctx, path, { ...csrf(), contentType: 'form' });
  const getZoom = (ctx, edn) =>
    datastar.actions.get(ctx, '/next/game/zoom?a=' + encodeURIComponent(edn), cardZoom.start());
  const saveSize = (ctx, width, top) =>
    send(ctx, '/next/game/page', `{:options {:log-width ${width}, :log-top ${top}}}`);

  // Each gets Datastar's ctx, with the element el and the event evt, then the attribute's args.
  const actions = {
    // POSTs edn, EDN text, to path. ds/post writes it.
    send,
    // POSTs the fields of el's form to path. ds/post-form writes it.
    sendForm,

    // A click on the card of el's data-card.
    cardClick: (ctx) =>
      send(ctx, '/next/game/card', `{:card ${ctx.el.dataset.card}, :shift ${ctx.evt.shiftKey}}`),
    // A drop area gets the card, unless move is false: the identity can be dragged, not moved.
    cardDragStart({ el, evt }, move = true) {
      evt.target.classList.add('dragged');
      if (move) evt.dataTransfer.setData('card', el.dataset.card);
    },
    cardDragEnd: ({ evt }) => evt.target.classList.remove('dragged'),
    cardImg: ({ el }) => cardImg(el),
    // Clicks el on Enter down or Space up, as a button does.
    keyClick: ({ el, evt }) => keyClick(evt, el),

    // A drop area el, with the server of its data-server.
    dropEnter: ({ evt }) => evt.target.classList.add('dragover'),
    dropLeave: ({ evt }) => evt.target.classList.remove('dragover'),
    dropOver: ({ evt }) => evt.preventDefault(),
    dropCard(ctx) {
      actions.dropLeave(ctx);
      const card = ctx.evt.dataTransfer.getData('card');
      const server = JSON.stringify(ctx.el.dataset.server);
      if (card) send(ctx, '/next/game/action', `{:command "move", :args {:server ${server}, :card ${card}}}`);
    },

    // The card zoom. zoom shows the one of edn, EDN text that zoom-handler reads.
    zoom: getZoom,
    // The card of el's data-card and data-title.
    zoomCard: (ctx) =>
      getZoom(ctx, `{:card ${ctx.el.dataset.card}, :title ${JSON.stringify(ctx.el.dataset.title)}}`),
    // The card title under the mouse, if any.
    zoomTitle(ctx) {
      const title = cardZoom.title(ctx.evt);
      if (title) getZoom(ctx, `{:title ${JSON.stringify(title)}}`);
    },
    zoomTitleOut: ({ evt }) => cardZoom.title(evt) && cardZoom.clear(),
    zoomClear: () => cardZoom.clear(),

    // A resize handle of the right pane. width and top are the default size, which a double press
    // sets. A drag shows the handle's card, if it has one, and keeps the size it leaves.
    paneDown(ctx, width, top) {
      if (pane.down(ctx.evt, ctx.el)) actions.paneReset(ctx, width, top);
      else if (ctx.el.dataset.card) actions.zoomCard(ctx);
    },
    // dir is the handle's: w, n or nw.
    paneMove: ({ evt }, dir) => pane.move(evt, dir),
    paneUp(ctx) {
      const size = pane.up();
      if (size) saveSize(ctx, ...size);
    },
    paneCancel: () => pane.up(),
    paneReset(ctx, width, top) {
      pane.size(width, top);
      saveSize(ctx, width, top);
    },

    // The zoom of the page, in the controls el.
    pageZoomIn: ({ el }) => zoom.step(el, 1),
    pageZoomOut: ({ el }) => zoom.step(el, -1),
    pageZoomReset: () => zoom.reset(),
    pageZoomControls: () => zoom.controls(),

    // The game timer el, see timer.tick for opts.
    timerTick: ({ el }, opts) => timer.tick(el, opts),
    timerToggle: ({ el }) => timer.toggle(el),
    localTime: ({ el }) => localTime(el),
    // Sends the replay file chosen next to the button el gzipped, so that a big one fits in a
    // request. The lobby's replay-handler starts it, and the page goes to the board, or it asks for
    // a valid file.
    async startReplay({ el }) {
      const file = el.closest('.button-bar').parentElement.querySelector('input[type=file]').files[0];
      const body = file ? await new Response(file.stream().pipeThrough(new CompressionStream('gzip'))).blob() : '';
      const res = await fetch('/next/lobby/replay', {
        method: 'POST',
        body,
        headers: { ...csrf().headers, 'Content-Type': 'application/gzip' },
      });
      if (res.status === 200) location.assign('/next/play');
    },
    // Asks a signed-out user to log in, as the SPA's authenticated does.
    login: () => jQuery('#login-form').modal('show'),
    logTime: (ctx, ms) => logTime(ms),
    timeline: ({ el }) => timeline(el),

    // The list el follows, see follow and ds/follow. pinned and unseen are names of signals.
    follow: ({ el }, pinned, unseen) => follow.start(el, pinned, unseen),
    // Puts the list found by selector, one that follows, at its end.
    toEnd: (ctx, selector) => follow.toEnd(document.querySelector(selector)),

    // The board's keys, on the window. to has what they send, see ds/callbacks: closeMenu while a
    // card menu is open, and space when Space does something.
    boardKeys: ({ evt }, to) => boardKeys[evt.type === 'keydown' ? 'down' : 'up'](evt, to),
    // The game chat's completions. to has what a choice sends: say sends the chat input's text,
    // sayMessage a message, and clear closes the completions.
    completionKeys: ({ evt }, to) => completions.keys(evt, to),
    // A click on el, inside a completion.
    completionPick({ el }, to) {
      const li = el.parentElement;
      completions.choose(li, to, li.dataset.autosend != null, true);
    },
    // The card title prompt. to has what a choice sends: clear closes the completions, and submit,
    // which only a player has, sends the title.
    titleKeys: ({ evt }, to) => title.keys(evt, to),
    titlePick: ({ el }, to) => title.fill(el.parentElement, to),

    // The menu under a chat message's name. A click on the name el shows or hides it.
    blockMenuToggle({ el }) {
      const menu = el.parentElement.querySelector('.block-menu');
      if (menu) menu.style.display = menu.style.display === 'block' ? 'none' : 'block';
    },
    // el is inside the menu.
    blockMenuClose({ el }) {
      el.closest('.block-menu').style.display = 'none';
    },
    countdown: ({ el }, end) => countdown(el, end),

    toastShow: ({ el }) => toast.show(el),
    toastHide: ({ el }) => toast.hide(el),
    // Shows the toast that el, a template, holds.
    toastFrom: ({ el }) => document.getElementById('toast-container').append(el.content.cloneNode(true)),
    gameSounds: (_, current, queued, volume) => gameSounds(current, queued, volume),
  };

  return {
    // Runs in <head>, so the page shows zoomed.
    init(s) {
      settings = s;
      applyZoom(zoomOf());
    },
    // Adds the actions to Datastar, its module. It runs before Datastar reads the page.
    register(module) {
      datastar = module;
      $ = module.root;
      for (const [name, apply] of Object.entries(actions)) module.action({ name, apply });
    },
    sounds,
  };
})();
