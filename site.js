// Site behavior: button halo, home page chart, news toggle, Scholar bars,
// paper filters, and the CV button. Each part runs only on pages that use it.
(() => {
  const $ = (sel, el = document) => el.querySelector(sel);
  const $$ = (sel, el = document) => [...el.querySelectorAll(sel)];
  const calm = () => matchMedia('(prefers-reduced-motion: reduce)').matches;

  // ---- Rainbow halo on click -------------------------------------------------
  document.addEventListener('click', (e) => {
    const glow = e.target.closest?.('.halo')?.querySelector(':scope > i');
    if (!glow) return;
    glow.animate(
      calm()
        ? [{ opacity: 1 }, { opacity: 0.65 }]
        : [
            { opacity: 1, transform: 'scale(1)' },
            { opacity: 1, transform: 'scale(1.12,1.5)', offset: 0.3 },
            { opacity: 0, transform: 'scale(1.35,2.3)' }
          ],
      { duration: 850, easing: 'ease-out' }
    );
  });

  // ---- Home page: many people, moving through time -----------------------------
  const plot = $('.plot');
  if (plot) {
    const canvas = $('canvas', plot), c = canvas.getContext('2d');
    const STOPS = [[176, 144, 232], [72, 200, 216], [88, 216, 160], [222, 202, 104], [224, 136, 180]];
    // Color stands for time: lavender on the left through pink on the right
    const hue = (t, a) => {
      t = Math.max(0, Math.min(0.9999, t)) * 4;
      const i = Math.floor(t), f = t - i;
      return `rgba(${STOPS[i].map((v, k) => Math.round(v + (STOPS[i + 1][k] - v) * f)).join(',')},${a})`;
    };
    let seed = 29;
    const rnd = () => (seed = (seed * 16807) % 2147483647) / 2147483647;
    const everyone = Array.from({ length: 120 }, () => ({
      off: (rnd() + rnd() + rnd() - 1.5) * 0.24, amp: 0.02 + rnd() * 0.045, freq: 3 + rnd() * 5,
      phase: rnd() * 6.28, speed: 0.045 + rnd() * 0.05, start: rnd(), size: 0.8 + rnd() * 1.7
    }));
    const mean = (u) => 0.82 - 0.53 / (1 + Math.exp(-8 * (u - 0.56)));
    let w = 0, h = 0, people = everyone;

    const resize = () => {
      const dpr = Math.min(devicePixelRatio || 1, 2);
      w = plot.clientWidth; h = plot.clientHeight;
      canvas.width = Math.round(w * dpr); canvas.height = Math.round(h * dpr);
      c.setTransform(dpr, 0, 0, dpr, 0, 0);
      c.lineCap = 'round';
      people = w < 700 ? everyone.slice(0, 60) : everyone;
    };
    const line = (color, width, x1, y1, x2, y2) => {
      c.strokeStyle = color; c.lineWidth = width;
      c.beginPath(); c.moveTo(x1, y1); c.lineTo(x2, y2); c.stroke();
    };
    const dot = (x, y, r, color) => { c.fillStyle = color; c.beginPath(); c.arc(x, y, r, 0, 7); c.fill(); };

    const draw = (s) => {
      c.clearRect(0, 0, w, h);
      for (const p of people) {
        const y = (u) => h * (mean(u) + p.off * (0.35 + 0.9 * u) + p.amp * Math.sin(u * p.freq + p.phase + s * 0.15));
        c.strokeStyle = 'rgba(190,205,255,.07)'; c.lineWidth = 1;  // the whole path, faintly
        c.beginPath(); c.moveTo(-0.02 * w, y(-0.02));
        for (let u = 0.01; u <= 1.03; u += 0.03) c.lineTo(u * w, y(u));
        c.stroke();
        const head = ((p.start + s * p.speed) % 1) * 1.3 - 0.05;   // where this person is now
        for (let k = 0; k < 22; k++) {
          const u = head - k * 0.0085;
          if (u < 1.03 && u > -0.03) line(hue(u, 0.95 * (1 - k / 22) ** 1.6), p.size * (1.2 - k / 28), u * w, y(u), (u - 0.0085) * w, y(u - 0.0085));
        }
        if (head < 1.02 && p.size > 1.7) {
          dot(head * w, y(head), 5, hue(head, 0.28)); dot(head * w, y(head), 3.2, hue(head, 0.45)); dot(head * w, y(head), 1.9, '#fff');
        }
      }
    };

    // Runs only while the chart is on screen; stands still for visitors who prefer less motion
    let frame = 0, clock = 9, last = 0, onScreen = true;
    const step = (now) => {
      if (now - last > 30) { clock += Math.min(now - last, 100) / 1000; last = now; draw(clock); }
      frame = requestAnimationFrame(step);
    };
    const run = () => {
      cancelAnimationFrame(frame);
      draw(clock);
      if (onScreen && !document.hidden && !calm()) { last = performance.now(); frame = requestAnimationFrame(step); }
    };
    new IntersectionObserver(([e]) => { onScreen = e.isIntersecting; run(); }).observe(plot);
    document.addEventListener('visibilitychange', run);
    matchMedia('(prefers-reduced-motion: reduce)').addEventListener('change', run);
    addEventListener('resize', () => { resize(); draw(clock); });
    resize();
    run();
  }

  // ---- News: show the first three, then the rest ---------------------------------
  const more = $('#news-more');
  if (more) {
    const extra = $$('.news-list .card-item').slice(3);
    const set = (open) => {
      extra.forEach((el) => (el.hidden = !open));
      more.setAttribute('aria-expanded', open);
      more.textContent = open ? 'Show fewer' : 'Show more news';
    };
    if (extra.length) {
      set(false);
      more.addEventListener('click', () => set(more.getAttribute('aria-expanded') !== 'true'));
    } else more.closest('.halo').remove();
  }

  // ---- Research: bars from research/scholar.json -----------------------------------
  const charts = $('.charts');
  if (charts) {
    fetch('/research/scholar.json').then((r) => (r.ok ? r.json() : Promise.reject(r.status))).then((d) => {
      const draw = (rows, noun, color) => {
        const max = Math.max(...rows.map((r) => r.n)), total = rows.reduce((s, r) => s + r.n, 0);
        const box = document.createElement('div');
        box.innerHTML = `<h2>${+total} ${noun}</h2>` + rows.map((r) =>
          `<div class="bar"><span>${+r.year}</span><span aria-hidden="true"><i style="width:${(r.n / max) * 100}%;background:${color}"></i></span><b>${+r.n}</b></div>`).join('');
        charts.append(box);
      };
      draw(d.citations, 'citations', 'var(--cyan)');
      draw(d.publications, 'publications', 'var(--gold)');
      const [y, m, day] = d.updated.split('-').map(Number);
      $('.source').textContent = 'Google Scholar, as of ' + new Date(y, m - 1, day).toLocaleDateString('en-US', { year: 'numeric', month: 'short', day: 'numeric' });
    }).catch((err) => console.warn('Scholar numbers unavailable', err));
  }

  // ---- Research: center a badge that stands alone -----------------------------------
  // The badges load from outside and hide themselves at zero, so watch until they settle
  const sets = $$('.badges').map((el) => ({ el, count: -1, same: 0 }));
  if (sets.length) {
    let checks = 0;
    const timer = setInterval(() => {
      for (const b of sets) {
        const count = [...b.el.children].filter((x) => x.offsetWidth > 10).length;
        b.same = count === b.count ? b.same + 1 : 0;
        b.count = count;
        if (b.same >= 3) b.el.classList.toggle('solo', count === 1);
      }
      if (++checks > 60) clearInterval(timer);
    }, 250);
  }

  // ---- Research: paper filters ---------------------------------------------------------
  const filters = $('.filters');
  if (filters) {
    const papers = $$('.paper');
    const years = [...new Set(papers.map((p) => p.dataset.year))].sort().reverse();
    ['All', 'First author', ...years].forEach((label, i) => {
      const wrap = document.createElement('span');
      wrap.className = 'halo';
      wrap.innerHTML = `<i aria-hidden="true"></i><button type="button" class="pill small" aria-pressed="${i === 0}"></button>`;
      const btn = wrap.lastChild;
      btn.textContent = label;
      btn.addEventListener('click', () => {
        $$('button', filters).forEach((b) => b.setAttribute('aria-pressed', b === btn));
        papers.forEach((p) => {
          p.hidden = !(label === 'All' || (label === 'First author' ? p.dataset.first === 'true' : p.dataset.year === label));
        });
      });
      filters.append(wrap);
    });
  }

  // ---- CV: Turnstile check, then open --------------------------------------------------------
  const WORKER_URL = 'https://turnstile-verify.follhim.workers.dev';
  const SITE_KEY = '0x4AAAAAADNayBUca6pR_5fG';

  let script, widget = null;
  const loadTurnstile = () => (script ??= new Promise((resolve, reject) => {
    window.onTurnstileLoad = resolve;
    const s = document.createElement('script');
    s.src = 'https://challenges.cloudflare.com/turnstile/v0/api.js?render=explicit&onload=onTurnstileLoad';
    s.onerror = () => { script = undefined; reject(new Error('Turnstile did not load')); };
    document.head.append(s);
  }));

  $$('[data-cv]').forEach((btn) => btn.addEventListener('click', async (e) => {
    e.preventDefault();
    const box = $('#turnstile-container'), status = $('#ts-status');
    if (widget !== null) return;
    btn.closest('.icon-links, .actions')?.after(box, status);
    const finish = (message) => {
      status.textContent = message;
      if (widget !== null) { turnstile.remove(widget); widget = null; }
    };
    status.textContent = 'Loading…';
    try { await loadTurnstile(); } catch { return finish('Could not load the check. Please try again.'); }
    if (widget !== null) return;
    status.textContent = '';
    widget = turnstile.render(box, {
      sitekey: SITE_KEY,
      execution: 'render',
      appearance: 'always',
      callback: async (token) => {
        status.textContent = 'Opening your CV…';
        let data = {};
        try {
          const res = await fetch(`${WORKER_URL}/verify`, {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ token })
          });
          data = await res.json();
        } catch (err) { console.error('Worker verification error:', err); }
        if (data.success && data.token) {
          finish('');
          location.href = `${WORKER_URL}/redeem?token=${data.token}`;
        } else finish('Verification failed. Please try again.');
      },
      'error-callback': () => finish('Verification error. Please try again.'),
      'expired-callback': () => finish('')
    });
  }));
})();
