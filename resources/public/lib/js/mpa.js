// Browser behaviour of the /next pages, as window.nr.
//
// A data-* attribute holds what needs Datastar: $signals and @actions, with a line of glue at most.
// DOM work and state kept between events go here, as functions that take and return values.
// They can't read signals or call actions, which exist only in Datastar expressions.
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
    // Call when asking for a zoom. Returns the AbortController its request takes.
    start() {
      zoomRequest?.abort();
      zoomRequest = new AbortController();
      document.querySelector('.card-zoom').classList.add('fade');
      document.querySelector('.right-pane > .implementation')?.remove();
      return zoomRequest;
    },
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

  // Toasts, like the SPA's toastr ones.
  const toast = {
    // Fades the toast el in, and out after 3 seconds.
    show(el) {
      el.animate({ opacity: [0, getComputedStyle(el).opacity] }, 300);
      setTimeout(() => toast.hide(el), 3000);
    },
    hide(el) {
      el.animate({ opacity: [getComputedStyle(el).opacity, 0] }, 1000).finished.then(() => el.remove());
    },
  };

  return {
    // Runs in <head>, so the page shows zoomed.
    init(s) {
      settings = s;
      applyZoom(zoomOf());
    },
    zoom,
    cardZoom,
    pane,
    timer,
    localTime,
    sounds,
    toast,
  };
})();
