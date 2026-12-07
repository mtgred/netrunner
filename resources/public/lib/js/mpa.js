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

  return {
    // Runs in <head>, so the page shows zoomed.
    init(s) {
      settings = s;
      applyZoom(zoomOf());
    },
    zoom,
    cardZoom,
  };
})();
