// Browser behaviour of the /next pages, as Datastar actions: an attribute calls one as @name(), see
// actions below. An action gets Datastar's ctx, with the element el and the event evt, then the
// attribute's args. It reads and sets the signal _name as $._name, and send sends data to a handler.
//
// window.nr has only what runs outside Datastar: init in <head>, register when Datastar loads, and
// playSounds for the server's scripts.
window.nr = (() => {
  // From init and register: the limits of the page zoom, Datastar's module, and its signals.
  let settings, datastar, $;

  const clamp = (lo, hi, x) => Math.max(lo, Math.min(hi, x));

  // A string, number or boolean as EDN text. ds/data reads ' as the quote of a string.
  const edn = (x) => JSON.stringify(x).replaceAll("'", '\\u0027');

  const csrf = () => ({ 'X-CSRF-Token': document.getElementById('sente-csrf-token').dataset.csrfToken });
  // POSTs to path, once: Datastar would abort it for the next one to the same path, and send it again
  // when the connection drops. options are Datastar's.
  const post = (ctx, path, options) => datastar.actions.post(ctx, path, {
    headers: csrf(),
    requestCancellation: 'disabled',
    retry: 'never',
    ...options,
  });
  // POSTs data, EDN text that the handler reads with ds/data, to path. The signals whose names don't
  // start with _ go with it.
  const send = (ctx, path, data, options) => post(ctx, path, {
    payload: datastar.actions.peek(ctx, () => ({ ...datastar.filtered({ exclude: /(^|\.)_/ }), data })),
    ...options,
  });
  const sendPage = (ctx, change) => send(ctx, '/next/game/page', change);
  // Sends a game command. The server answers when it's done and the board is sent. Until then another
  // one does nothing, as in the SPA: its click was on a board that is about to change.
  let commanding = false;
  const sendCommand = async (ctx, path, data) => {
    if (commanding) return;
    commanding = true;
    try { await send(ctx, path, data); } finally { commanding = false; }
  };

  // The elements that ask @isNew() and that the page loaded with.
  let loaded;

  // Takes the focus from a card's element that becomes another card's, and from a button without an id
  // that does something else now, or Space would press what came in place of the clicked one. One
  // that is only turned off keeps it.
  const focusGuard = new MutationObserver(([{ target, attributeName }]) => {
    if (target.hasAttribute(attributeName)) target.blur();
  });

  // The zoom of the page is the device's: a fraction, in localStorage.
  const pageZoom = () => {
    const z = parseFloat(localStorage.getItem('zoom'));
    return z >= settings.zoomMin && z <= settings.zoomMax ? z : settings.zoomDefault;
  };
  const applyPageZoom = () => {
    const z = pageZoom() === settings.zoomDefault ? '' : String(pageZoom());
    const { style, classList } = document.documentElement;
    style.zoom = z;
    style.setProperty('--app-zoom', z);
    classList.toggle('app-zoomed', z !== '');
  };

  // The card zoom's request, and the data of the card that is zoomed. Only the last zoom asked for shows.
  let zoomRequest, zoomed;
  // The card title under the mouse, as the SPA's card-preview-mouse-over finds it.
  const titleUnder = ({ target }) =>
    target.dataset?.cardTitle || (target.tagName === 'BUTTON' && target.firstChild?.dataset?.cardTitle);

  // The drag of the right pane's resize handles: where it started, and the last press of one.
  let drag, lastDown = -Infinity;
  // The right pane's size is in two CSS variables.
  const paneStyle = (el) => el.closest('.right-pane').style;
  const paneSize = (el) => ['--log-width', '--log-top'].map((name) => parseFloat(paneStyle(el).getPropertyValue(name)));

  // Moves the highlight in a list of completions on an arrow key. The signal hi has its index, -1 for
  // none. Returns the completion that a key can choose: the highlighted one, or the only one.
  const completion = (evt, list, hi) => {
    const items = document.querySelectorAll(list + ' .command-match'), n = items.length;
    const step = { ArrowDown: 1, ArrowUp: -1 }[evt.key];
    if (n && step) {
      evt.preventDefault();
      $[hi] = $[hi] < 0 ? (step > 0 ? 0 : n - 1) : ($[hi] + n + step) % n;
    }
    return items[n === 1 ? 0 : $[hi]];
  };
  // Sends a chat message, or puts a command in the chat input, and sends it too if it can go as it
  // is and sendNow.
  const chooseChat = (ctx, li, sendNow) => {
    const { message, completion, autosend } = li.dataset, input = document.getElementById('log-text-input');
    $._chatHi = -1;
    if (message != null) {
      $._logPinned = true;
      return send(ctx, '/next/game/say', `{:msg ${edn(message)}}`);
    }
    $._chat = completion + ' ';
    if (sendNow && autosend != null) return input.form.requestSubmit();
    sendPage(ctx, '{:completing nil}');
    input.focus();
  };
  // Puts a card title in the prompt's input.
  const chooseTitle = (ctx, li) => {
    const input = document.getElementById('card-title');
    $._titleHi = -1;
    input.value = li.dataset.completion;
    sendPage(ctx, '{:title-typed nil}');
    input.focus();
  };

  const toasts = () => document.getElementById('toast-container');
  // What the last toast shown says. Another one that says it doesn't show, until none is left.
  let lastToast;

  const actions = {
    // ds/post writes it, and @edn in its data.
    send,
    // The same to the page's own URL. ds/act writes it.
    act: (ctx, data) => send(ctx, location.pathname, data),
    edn: (ctx, x) => edn(x),
    // POSTs the fields of el's form to path. ds/post-form writes it.
    sendForm: (ctx, path) => post(ctx, path, { contentType: 'form' }),

    // Runs what keys, from ds/by-key, has for the key, with the Ctrl or Shift held if it has that. On
    // the window, a key that the focused element uses is left to it: a text field uses all but
    // Escape, a button or a card uses Enter and Space.
    byKey({ evt }, keys) {
      const { key, ctrlKey, shiftKey } = evt, focused = document.activeElement;
      const used = ['text', 'password', 'textarea'].includes(focused.type)
        ? key !== 'Escape'
        : ['Enter', ' '].includes(key) && (focused.type != null || focused.hasAttribute('tabindex'));
      if (used && evt.currentTarget === window) return;
      const held = ctrlKey ? 'Ctrl+' : shiftKey ? 'Shift+' : '';
      (keys[held + key] ?? keys[key])?.();
    },
    // A number key picks an item of the open card menu, else a button of the button pane: 1 is the
    // first and 0 the tenth. Down focuses it, and up clicks it.
    numberKey({ evt }) {
      const menu = document.querySelector('.active-menu');
      const items = menu ? menu.querySelectorAll('li') : document.querySelectorAll('.button-pane button');
      const el = items[(+evt.key + 9) % 10];
      if (evt.type === 'keydown') el?.focus();
      else if (el && el === document.activeElement) {
        el.click();
        el.blur();
      }
    },
    // Clicks el on Enter down or Space up, as a button does. The click has the key's shift.
    keyClick({ el, evt }) {
      if (evt.key === (evt.type === 'keydown' ? 'Enter' : ' ')) {
        el.dispatchEvent(new MouseEvent('click', { shiftKey: evt.shiftKey }));
      }
    },

    // Whether el came into the page after it loaded. What the page loads with isn't news.
    isNew: ({ el }) => !loaded.has(el),

    // A change of the page with a game :command. board.clj's post-page writes it.
    command: (ctx, change) => sendCommand(ctx, '/next/game/page', change),
    // A click on the card of el's data-card.
    cardClick: (ctx) =>
      sendCommand(ctx, '/next/game/card', `{:card ${ctx.el.dataset.card}, :shift ${ctx.evt.shiftKey}}`),
    // A drop area gets the card, unless move is false: the identity can be dragged, not moved.
    cardDragStart({ el, evt }, move = true) {
      evt.target.classList.add('dragged');
      if (move) evt.dataTransfer.setData('card', el.dataset.card);
    },
    cardDragEnd: ({ evt }) => evt.target.classList.remove('dragged'),
    // Turns the start box's card over after ms. The server sends it turned over already.
    flipCard: ({ el }, ms) => el.parentElement.querySelector('.flipper').animate(
      { transform: ['none', 'rotateY(180deg)'] }, { delay: ms, duration: 600, easing: 'ease', fill: 'backwards' }),
    // Hides the card image el while it doesn't load, so the card's name under it shows.
    cardImg({ el }) {
      const show = () => { el.style.display = el.naturalWidth ? '' : 'none'; };
      el.addEventListener('load', show);
      el.addEventListener('error', show);
      if (el.complete) show();
    },
    // A drop area el, with the server of its data-server.
    dropEnter: ({ evt }) => evt.target.classList.add('dragover'),
    dropLeave: ({ evt }) => evt.target.classList.remove('dragover'),
    dropOver: ({ evt }) => evt.preventDefault(),
    dropCard(ctx) {
      actions.dropLeave(ctx);
      const card = ctx.evt.dataTransfer.getData('card');
      if (card) actions.command(ctx, `{:command "move", :args {:server ${edn(ctx.el.dataset.server)}, :card ${card}}}`);
    },

    // Shows the card zoom of data, which zoom-handler reads.
    zoom(ctx, data) {
      zoomed = data;
      zoomRequest?.abort();
      zoomRequest = new AbortController();
      document.querySelector('.card-zoom').classList.add('fade');
      return send(ctx, '/next/game/zoom', data, { requestCancellation: zoomRequest });
    },
    // The card of el's data-card and data-title.
    zoomCard: (ctx) => actions.zoom(ctx, `{:card ${ctx.el.dataset.card}, :title ${edn(ctx.el.dataset.title)}}`),
    // The card title under the mouse, if any.
    zoomTitle(ctx) {
      const title = titleUnder(ctx.evt);
      if (title) actions.zoom(ctx, `{:title ${edn(title)}}`);
    },
    zoomTitleOut: ({ evt }) => titleUnder(evt) && actions.zoomClear(),
    // Shows the zoomed card as the options now have it.
    zoomAgain: (ctx) => zoomed && actions.zoom(ctx, zoomed),
    zoomClear() {
      zoomed = null;
      zoomRequest?.abort();
      const zoom = document.querySelector('.card-zoom');
      zoom.classList.remove('fade');
      zoom.replaceChildren();
    },

    // Sets the right pane's size, and saves it.
    setPaneSize(ctx, width, top) {
      paneStyle(ctx.el).setProperty('--log-width', width + 'px');
      paneStyle(ctx.el).setProperty('--log-top', top + 'px');
      sendPage(ctx, `{:options {:log-width ${width}, :log-top ${top}}}`);
    },
    // A resize handle el of the right pane. A drag shows the handle's card, if it has one, and saves
    // the size it leaves. A double press sets the size to width and top, the default.
    paneDown(ctx, width, top) {
      const { el, evt } = ctx;
      evt.preventDefault();
      const twice = evt.timeStamp - lastDown < 350;
      lastDown = evt.timeStamp;
      if (twice) return actions.setPaneSize(ctx, width, top);
      el.setPointerCapture(evt.pointerId);
      drag = { x: evt.clientX, y: evt.clientY, size: paneSize(el) };
      if (el.dataset.card) actions.zoomCard(ctx);
    },
    // dir is the handle's: w, n or nw.
    paneMove({ el, evt }, dir) {
      if (!drag) return;
      drag.dir = dir;
      const style = paneStyle(el), [width, top] = drag.size;
      if (dir.includes('w')) style.setProperty('--log-width', clamp(100, window.innerWidth - 300, width - (evt.clientX - drag.x)) + 'px');
      if (dir.includes('n')) style.setProperty('--log-top', clamp(0, window.innerHeight - 100, top + (evt.clientY - drag.y)) + 'px');
    },
    paneUp(ctx) {
      if (drag?.dir) {
        // The board may have come again since the last move, with the size from before the drag.
        actions.paneMove(ctx, drag.dir);
        actions.setPaneSize(ctx, ...paneSize(ctx.el));
      }
      actions.paneCancel();
    },
    paneCancel() {
      if (drag) actions.zoomClear();
      drag = null;
    },

    // Zooms the page in, dir 1, or out, dir -1, or sets it back, dir 0. $_pageZoom is the zoom.
    pageZoom(ctx, dir) {
      const { zoomMin, zoomMax, zoomStep, zoomDefault } = settings;
      const z = dir ? Math.round((pageZoom() + dir * zoomStep) * 100) / 100 : zoomDefault;
      localStorage.setItem('zoom', clamp(zoomMin, zoomMax, z));
      applyPageZoom();
      $._pageZoom = pageZoom();
    },

    // Shows in the game timer el the time since start, or left until end, in ms. Its spans are the
    // minutes, their label, the seconds and their label.
    timerTick({ el }, { start, end }) {
      const t = Math.floor((end ? end - Date.now() : Date.now() - start) / 1000);
      const m = Math.abs(Math.trunc(t / 60)), [minutes, , seconds] = el.children;
      const colour = !end ? '' : t <= 0 ? ' danger' : m <= 2 ? ' red' : m <= 5 ? ' yellow' : '';
      minutes.textContent = (end && t <= 0 ? '-' : '') + m;
      seconds.textContent = Math.abs(t) % 60;
      el.className = 'float-center timer' + colour;
    },
    // Counts down in el to end, a time in ms, as the SPA's tournament countdown does.
    countdown({ el }, end) {
      const s = Math.trunc((end - Date.now()) / 1000), m = Math.trunc(s / 60);
      el.textContent = m + ' minutes and ' + Math.abs(s % 60) + ' seconds remaining until the round ends';
      el.style.color = m <= 0 ? 'red' : '';
    },
    // Shows the instant in el's data-i18n-param-timestamp as the browser's local time.
    localTime({ el }) {
      const instant = el.dataset.i18nParamTimestamp, time = new Date(instant).toLocaleTimeString();
      el.textContent = el.textContent.replace(instant, time);
      el.dataset.i18nParamTimestamp = time;
    },
    // A log line's time, in the browser's time zone, as the SPA shows it.
    logTime: (ctx, ms) => '[' + new Date(ms).toLocaleTimeString().replace(/\s\w*/g, '') + ']',

    // Scrolls the replay timeline el so that its active step is in the middle. It waits for a frame:
    // measured now, the log is without its times, so shorter, and would lose its place.
    timeline: ({ el }) => requestAnimationFrame(() => {
      const step = el.querySelector('.active-step')?.getBoundingClientRect(), box = el.getBoundingClientRect();
      if (step) el.scrollLeft += step.left + step.width / 2 - (box.left + box.width / 2);
    }),
    // Sends the replay file chosen next to the button el gzipped, so that a big one fits in a
    // request. The lobby's replay-handler opens it, and the page goes to its board, or it asks for a
    // valid file.
    async startReplay(ctx) {
      const file = ctx.el.closest('.button-bar').parentElement.querySelector('input[type=file]').files[0];
      const body = file ? await new Response(file.stream().pipeThrough(new CompressionStream('gzip'))).blob() : '';
      const res = await fetch('/next/lobby/replay', {
        method: 'POST',
        body,
        headers: { ...csrf(), 'Content-Type': 'application/gzip' },
      });
      if (res.ok) location.assign('/next/play?replay=' + await res.text());
      else send(ctx, '/next/lobby/act', '{:action :invalid-replay}');
    },

    // Keeps the list el at its end while items are added, unless the user scrolled up, see ds/follow.
    // pinned and unseen are names of signals.
    follow({ el }, pinned, unseen) {
      $[pinned] = true;
      if (unseen) $[unseen] = 0;
      el.addEventListener('scroll', () => { $[pinned] = el.scrollHeight - el.scrollTop - el.clientHeight < 15; });
      new MutationObserver((mutations) => {
        if ($[pinned]) el.scrollTop = el.scrollHeight;
        else if (unseen) $[unseen] += mutations.reduce((n, m) => n + (m.target === el && !m.nextSibling ? m.addedNodes.length : 0), 0);
      }).observe(el, { childList: true, subtree: true });
      // A list in a tab that is hidden can't scroll until it shows.
      new ResizeObserver(() => { if ($[pinned]) el.scrollTop = el.scrollHeight; }).observe(el);
    },
    // Puts the chat's list el where it was when the user left the page, unless that was its end. The
    // messages that came since are new.
    chatPlace({ el }) {
      const messages = () => [...el.querySelectorAll('.message')];
      const top = (e) => e.getBoundingClientRect().top;
      const { first, seen } = JSON.parse(sessionStorage.getItem('chat-place') ?? '{}');
      const at = messages().find((m) => m.id === first);
      if (at) {
        $._chatPinned = false;
        el.scrollTop += top(at) - top(el);
        $._newMsgs = Math.max(0, messages().reverse().findIndex((m) => m.id === seen));
      }
      addEventListener('pagehide', () => {
        const place = $._chatPinned ? {} : {
          first: messages().find((m) => top(m) >= top(el))?.id,
          seen: messages().at(-1 - $._newMsgs)?.id,
        };
        sessionStorage.setItem('chat-place', JSON.stringify(place));
      });
    },

    // The chat input's keys while it has completions: commands, or the messages of the message menu.
    completionKeys(ctx) {
      const { evt } = ctx, li = completion(evt, '.log-text-input', '_chatHi');
      if (!li || !['Enter', ' ', 'ArrowRight', 'Tab'].includes(evt.key)) return;
      // The text already has more than the command. The server didn't answer that yet.
      if (evt.target.value.startsWith(li.dataset.completion + ' ')) return;
      evt.preventDefault();
      if (li.dataset.message == null || evt.key === 'Enter') chooseChat(ctx, li, evt.key === 'Enter');
    },
    // A click on el, inside a completion.
    completionPick: (ctx) => chooseChat(ctx, ctx.el.parentElement, true),
    // The card title prompt's keys. Enter takes the highlighted title, else it sends the title.
    titleKeys(ctx) {
      const { evt } = ctx, li = completion(evt, '.card-title-select', '_titleHi'), highlighted = $._titleHi >= 0;
      if (evt.key === 'Escape') sendPage(ctx, '{:title-typed nil}');
      if (evt.key === 'Enter' || (li && ['Tab', 'ArrowRight'].includes(evt.key))) {
        evt.preventDefault();
        if (li) chooseTitle(ctx, li);
        if (evt.key === 'Enter' && !highlighted) document.getElementById('card-submit').click();
      }
    },
    titlePick: (ctx) => chooseTitle(ctx, ctx.el.parentElement),

    // Asks a signed-out user to log in, as the SPA's authenticated does.
    login: () => jQuery('#login-form').modal('show'),

    // Fades the toast el in, and out after its data-time-out, 3000 ms by default and 0 to stay. The
    // mouse keeps it, and it goes 1 second after, or its time out when it has one.
    toastShow(ctx) {
      const { el } = ctx, { timeOut } = el.dataset, message = el.querySelector('.toast-message').innerHTML;
      if (message === lastToast) return el.remove();
      lastToast = message;
      let timer;
      const fadeIn = () => el.animate({ opacity: [0, getComputedStyle(el).opacity] }, 300);
      const hideAfter = (ms) => { if (ms > 0) timer = setTimeout(() => actions.toastHide(ctx), ms); };
      fadeIn();
      hideAfter(+(timeOut ?? 3000));
      el.addEventListener('mouseenter', () => {
        clearTimeout(timer);
        if (!el.hiding) return;
        el.hiding.cancel();
        el.hiding = null;
        fadeIn();
      });
      el.addEventListener('mouseleave', () => hideAfter(+(timeOut ?? 1000)));
    },
    toastHide({ el }) {
      if (el.hiding) return;
      el.hiding = el.animate({ opacity: [getComputedStyle(el).opacity, 0] }, 1000);
      el.hiding.onfinish = () => {
        el.remove();
        if (!toasts().querySelector('.toast')) lastToast = undefined;
      };
    },
    // Shows the toast that el, a template, holds.
    toastFrom: ({ el }) => toasts().append(el.content.cloneNode(true)),
  };

  // Tells the user when the connection is lost, and when it's back, by the stream that all of their
  // pages have: when the second try to open it again fails, or when nothing came for 12 seconds. The
  // server sends something every 5. After such a silence all streams are opened again, until each of
  // them, the awaited, has sent something: one can hang on an old connection.
  let tries = 0, quiet, awaited = new Set();
  const watchConnection = ({ detail: { type, el, argsRaw } }) => {
    if (type === 'error' && ['401', '403'].includes(argsRaw.status)) {
      // What a signed-out user clicked needs an account. Else the page is out of date: the server
      // restarted, or the user signed in or out in another tab.
      const signedOut = document.getElementById('login-form') && argsRaw.status === '401';
      return signedOut ? actions.login() : location.reload();
    }
    const sent = type.startsWith('datastar-');
    if (sent) awaited.delete(el.id);
    if (el.id !== '/next/status/stream') return;
    const show = (id) => actions.toastFrom({ el: document.getElementById(id) });
    if (type === 'retrying' && ++tries === 2) show('connection-lost');
    if (!sent || awaited.size) return;
    if (tries > 1) {
      // A command that got lost has no answer.
      commanding = false;
      toasts().replaceChildren();
      lastToast = undefined;
      show('connection-back');
    }
    tries = 0;
    clearInterval(quiet);
    quiet = setInterval(() => {
      if (document.hidden) return;
      if (tries < 2) show('connection-lost');
      tries = 2;
      awaited = new Set([...document.querySelectorAll('[id$="/stream"]')].map((stream) => stream.id));
      // Datastar then closes the streams and opens them again.
      document.dispatchEvent(new Event('visibilitychange'));
    }, 12000);
  };

  return {
    // Runs in <head>, so the page shows zoomed. The server shows dates in the time zone of the cookie.
    init(s) {
      settings = s;
      applyPageZoom();
      const zone = encodeURIComponent(Intl.DateTimeFormat().resolvedOptions().timeZone);
      document.cookie = `time-zone=${zone};path=/;max-age=34560000;samesite=lax`;
    },
    // Adds the actions to Datastar's module, before Datastar reads the page.
    register(module) {
      datastar = module;
      $ = module.root;
      $._pageZoom = pageZoom();
      loaded = new Set(document.querySelectorAll('[data-init*="@isNew()"]'));
      for (const [name, apply] of Object.entries(actions)) module.action({ name, apply });
      document.addEventListener('datastar-fetch', watchConnection);
      document.addEventListener('focusin', ({ target }) => {
        const button = target.matches('button:not([id])');
        focusGuard.disconnect();
        focusGuard.observe(target, { attributeFilter: button ? ['data-on:click', 'data-on:click__prevent'] : ['data-card'] });
      });
    },
    // Plays the sounds named, as nr.sounds' play-sfx does. volume is 0 to 1.
    playSounds(names, volume) {
      const ext = new Audio().canPlayType('audio/ogg') ? '.ogg' : '.mp3';
      for (const name of names) {
        const audio = new Audio('/sound/' + name + ext);
        audio.volume = volume;
        audio.play().catch(() => {});
      }
    },
  };
})();
