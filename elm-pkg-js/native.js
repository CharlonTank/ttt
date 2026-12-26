// The iPhone and Android app (capacitor/) loads this site in its web view and injects window.Capacitor, whose
// nativePromise / addListener reach the plugins without bundling @capacitor/core. See src/Native.elm.
exports.init = async function (app) {
  const cap = window.Capacitor;
  const isNative = !!(cap && typeof cap.isNativePlatform === 'function' && cap.isNativePlatform() && cap.nativePromise);
  const send = (value) => app.ports.nativeIn_.send(value);
  const num = (key) => Number(localStorage.getItem(key) || '0') || 0;
  let listening = false;

  // Signing up for notifications needs the network. Refused without it (the app also opens in airplane mode), it is
  // asked again when the network is back, and from time to time in case the phone does not say so.
  let signedUp = false;
  let retry = 0;
  let retryIn = 30000;
  const register = () => {
    clearTimeout(retry);
    cap.nativePromise('PushNotifications', 'register').catch((e) => console.log('[native] push register failed', e));
  };

  function listen() {
    if (listening) return;
    listening = true;
    cap.addListener('PushNotifications', 'registration', (t) => {
      signedUp = true;
      clearTimeout(retry);
      send({ kind: 'pushToken', token: String((t && t.value) || '') });
    });
    cap.addListener('PushNotifications', 'registrationError', (e) => {
      console.log('[native] push registration error', e);
      clearTimeout(retry);
      retry = setTimeout(register, retryIn);
      retryIn = Math.min(retryIn * 2, 3600000);
    });
    window.addEventListener('online', () => {
      if (!signedUp) register();
    });
    // A tapped notification: the app opens (or comes back) on the site, which reconnects by itself
    cap.addListener('PushNotifications', 'pushNotificationActionPerformed', (a) => {
      const data = (a && a.notification && a.notification.data) || {};
      send({ kind: 'pushOpened', what: String(data.kind || '') });
    });
  }

  // Android shows a notification in a channel: this one rings with the app's sound (res/raw/morpion.ogg). A channel's
  // sound can't change once created; its name follows the phone's language.
  async function channel() {
    if (cap.getPlatform() !== 'android') return;
    const fr = /^fr/i.test(navigator.language || '');
    await cap
      .nativePromise('PushNotifications', 'createChannel', {
        id: 'morpion',
        name: fr ? 'Parties et défis' : 'Games and challenges',
        description: fr ? 'Ton tour, les défis acceptés, les rappels' : 'Your turn, accepted challenges, reminders',
        importance: 5,
        sound: 'morpion',
        vibration: true,
        visibility: 1,
      })
      .catch((e) => console.log('[native] channel failed', e));
  }

  async function permission() {
    try {
      const r = await cap.nativePromise('PushNotifications', 'checkPermissions');
      return (r && r.receive) || 'prompt';
    } catch (e) {
      return 'prompt';
    }
  }

  // The installed app: version and build (@capacitor/app), and the channel its build wrote in the user agent
  // (capacitor.config.json appendUserAgent "MorpionApp/adhoc" or "MorpionApp/store"): see src/AppVersions.elm
  // (Not named "app": that would hide init's app, and its ports with it: the bug of v49.)
  let installed = null;
  async function installedApp() {
    if (installed) return installed;
    const channel = (/MorpionApp\/(\w+)/.exec(navigator.userAgent || '') || [])[1] || 'store';
    try {
      const r = await cap.nativePromise('App', 'getInfo');
      installed = { version: String((r && r.version) || ''), build: parseInt((r && r.build) || '0', 10) || 0, channel };
    } catch (e) {
      installed = { version: '', build: 0, channel };
    }
    return installed;
  }

  // A plugin this build of the app has (older builds load this same page)
  const has = (name) =>
    isNative &&
    ((typeof cap.isPluginAvailable === 'function' && cap.isPluginAvailable(name)) ||
      (Array.isArray(cap.PluginHeaders) && cap.PluginHeaders.some((h) => h && h.name === name)));

  // Sign in with Apple and Game Center: the iPhone app's own plugins (capacitor/ios/App/App/AppDelegate.swift), the
  // first in builds from 4 on, the second from version 1.2 on
  const hasApple = () => has('AppleSignIn') && cap.getPlatform() === 'ios';
  const hasGameCenter = () => has('GameCenter') && cap.getPlatform() === 'ios';

  // The screen stays on while a game is on it: the app's plugin, else the browser's own wake lock, which the browser
  // drops when the page is hidden (asked again when it comes back)
  let awake = false;
  let wakeLock = null;
  async function keepAwake(on) {
    awake = on;
    if (has('KeepAwake')) {
      cap.nativePromise('KeepAwake', on ? 'keepAwake' : 'allowSleep').catch(() => {});
      return;
    }
    if (!navigator.wakeLock) return;
    try {
      if (on && !wakeLock && document.visibilityState === 'visible') {
        const lock = await navigator.wakeLock.request('screen');
        lock.addEventListener('release', () => wakeLock === lock && (wakeLock = null));
        if (awake) wakeLock = lock;
        else lock.release();
      } else if (!on && wakeLock) {
        const lock = wakeLock;
        wakeLock = null;
        await lock.release();
      }
    } catch (e) {
      // Low battery mode, or a browser that refuses: the screen follows the phone's setting
    }
  }
  document.addEventListener('visibilitychange', () => awake && document.visibilityState === 'visible' && keepAwake(true));
  if (has('KeepAwake')) cap.nativePromise('KeepAwake', 'allowSleep').catch(() => {});

  // The store's own rating request, 2.5 s after a win (the ending has played), once per version of the app. Never in
  // the friends' builds: they can't rate.
  async function review() {
    if (!has('InAppReview')) return;
    const { version, channel } = await installedApp();
    if (!version || channel === 'adhoc' || localStorage.getItem('reviewAsked') === version) return;
    setTimeout(() => {
      if (document.visibilityState !== 'visible') return;
      cap.nativePromise('InAppReview', 'requestReview').then(
        () => localStorage.setItem('reviewAsked', version),
        (e) => console.log('[native] review', e),
      );
    }, 2500);
  }

  // Game Center (src/Achievements.elm says what was earned): the best of each stays on the device, and leaves for Game
  // Center when it does not have it yet. The first one signs the player in; from then on, every launch does.
  const read = (key) => {
    try {
      return JSON.parse(localStorage.getItem(key) || '{}') || {};
    } catch (e) {
      return {};
    }
  };
  let reporting = null;
  async function report() {
    if (!hasGameCenter()) return;
    if (reporting) return reporting;
    reporting = (async () => {
      const who = await cap.nativePromise('GameCenter', 'authenticate');
      if (!who || !who.player) return;
      localStorage.setItem('gcSeen', '1');
      const key = 'gcReported:' + who.player;
      const earned = read('gcEarned');
      const sent = read(key);
      const items = Object.keys(earned)
        .filter((id) => earned[id] > (sent[id] || 0))
        .map((id) => ({ id: 'morpion.' + id, percent: earned[id] }));
      if (!items.length) return;
      await cap.nativePromise('GameCenter', 'report', { items });
      for (const { id, percent } of items) sent[id.slice('morpion.'.length)] = percent;
      localStorage.setItem(key, JSON.stringify(sent));
    })()
      .catch((e) => console.log('[native] game center', String((e && e.message) || e)))
      .finally(() => (reporting = null));
    return reporting;
  }
  async function achievements(list) {
    const earned = read('gcEarned');
    let news = false;
    for (const { id, percent } of list || []) {
      if (percent > (earned[id] || 0)) {
        earned[id] = percent;
        news = true;
      }
    }
    if (!news) return;
    localStorage.setItem('gcEarned', JSON.stringify(earned));
    if (reporting) await reporting;
    report();
  }
  if (hasGameCenter() && localStorage.getItem('gcSeen')) report();

  async function status(push) {
    send({
      kind: 'native',
      platform: cap.getPlatform(),
      push: push,
      notNow: num('pushNotNow'),
      askedAt: num('pushAskedAt'),
      app: await installedApp(),
      apple: hasApple(),
      gameCenter: hasGameCenter(),
    });
    if (push === 'granted') {
      listen();
      channel().then(register);
    }
  }

  // The app's share sheet, else the browser's, else the clipboard
  async function share(msg) {
    const data = { title: msg.title, text: msg.text, url: msg.url };
    if (isNative) {
      try {
        await cap.nativePromise('Share', 'share', { ...data, dialogTitle: msg.title });
        return;
      } catch (e) {
        if (/cancel/i.test(String((e && e.message) || e))) return;
      }
    }
    if (navigator.share) {
      try {
        await navigator.share(data);
        return;
      } catch (e) {
        if (e && e.name === 'AbortError') return;
      }
    }
    try {
      await navigator.clipboard.writeText(msg.url);
    } catch (e) {
      const area = document.createElement('textarea');
      area.value = msg.url;
      document.body.appendChild(area);
      area.select();
      document.execCommand('copy');
      area.remove();
    }
    send({ kind: 'copied' });
  }

  // A challenge link (https://morpion.lamdera.app/d/CODE) opened the app: load that page, the game reads the code.
  // getLaunchUrl keeps answering the same link for the whole launch, hence the sessionStorage guard.
  function openLink(url) {
    try {
      const u = new URL(url);
      if (u.host === location.host && /^\/d\/[A-Za-z0-9]{4,12}$/.test(u.pathname)) location.assign(u.pathname);
    } catch (e) {}
  }
  // Shaking the phone opens the feedback window with a picture of the screen (src/Feedback.elm). As in Tamalou
  // (godot/scripts/client/shake.gd) and Memzy (retiens/js/main.js): a jolt is a sample JOLT times stronger than gravity
  // at rest (its own average over calm samples); JOLTS jolts at least GAP_MS apart within WINDOW_MS make a shake, then
  // nothing for QUIET_MS. On the iPhone WebKit gives the motion only after DeviceMotionEvent.requestPermission(), asked
  // during a touch; Capacitor grants it without a dialog. Only in the apps: a browser would ask the player.
  const shake = {
    JOLT: 2.4,
    JOLTS: 3,
    GAP_MS: 90,
    WINDOW_MS: 1100,
    QUIET_MS: 4000,
    rest: 0,
    jolts: [],
    quietUntil: 0,
    listening: false,
    asked: 0,
    busy: false,
    feed(a, now) {
      if (!a) return false;
      const m = Math.hypot(a.x || 0, a.y || 0, a.z || 0);
      if (m < 0.0001) return false;
      if (this.rest <= 0) {
        this.rest = m;
        return false;
      }
      if (m < this.rest * 1.5) this.rest += (m - this.rest) * 0.02;
      if (now < this.quietUntil || m < this.rest * this.JOLT) return false;
      if (this.jolts.length && now - this.jolts[this.jolts.length - 1] < this.GAP_MS) return false;
      this.jolts.push(now);
      while (this.jolts.length && now - this.jolts[0] > this.WINDOW_MS) this.jolts.shift();
      if (this.jolts.length < this.JOLTS) return false;
      this.jolts = [];
      this.quietUntil = now + this.QUIET_MS;
      return true;
    },
    // What the feedback carries about the motion (Charles 16/12: « Le secouage ne marche plus »): enough to see why
    // a shake did nothing on his phone when the simulator's works.
    permission: 'pas demandée',
    events: 0,
    strongest: [],
    shakes: 0,
    captureMs: -1,
    note(m, now) {
      this.events++;
      this.strongest.push([now, m]);
      while (this.strongest.length && now - this.strongest[0][0] > 10000) this.strongest.shift();
    },
    diag() {
      const max = this.strongest.reduce((a, s) => Math.max(a, s[1]), 0);
      return [
        `écoute ${this.listening ? 'oui' : 'non'}`,
        `permission ${this.permission}`,
        `${this.events} mesures`,
        `repos ${this.rest.toFixed(1)}`,
        `plus forte (10 s) ${max.toFixed(1)}, seuil ${(this.rest * this.JOLT).toFixed(1)}`,
        `${this.shakes} secousses`,
        this.captureMs >= 0 ? `capture ${this.captureMs} ms` : 'pas de capture',
        this.busy ? 'capture en cours' : '',
      ]
        .filter(Boolean)
        .join(' · ');
    },
    listen() {
      if (this.listening) return;
      this.listening = true;
      window.addEventListener('devicemotion', (e) => {
        const a = e.accelerationIncludingGravity;
        const now = Date.now();
        if (a) this.note(Math.hypot(a.x || 0, a.y || 0, a.z || 0), now);
        if (this.feed(a, now)) this.shaken();
      });
    },
    async shaken() {
      if (this.busy || document.getElementById('feedback')) return;
      this.busy = true;
      this.shakes++;
      const started = Date.now();
      let shot = '';
      try {
        shot = await capture();
      } finally {
        this.busy = false;
        this.captureMs = Date.now() - started;
      }
      send({ kind: 'shake', shot });
      send({ kind: 'diag', text: this.diag() });
    },
    start() {
      const D = window.DeviceMotionEvent;
      if (!D) return;
      if (typeof D.requestPermission !== 'function') {
        this.permission = 'sans demande';
        return this.listen();
      }
      const off = () => {
        document.removeEventListener('touchend', ask, true);
        document.removeEventListener('click', ask, true);
      };
      const ask = () => {
        if (this.listening || this.asked >= 3) return off();
        this.asked++;
        D.requestPermission()
          .then((r) => {
            this.permission = String(r);
            if (r === 'granted') {
              this.listen();
              off();
            }
          })
          .catch((e) => {
            this.permission = 'erreur ' + String((e && e.message) || e).slice(0, 60);
            console.log('[native] motion', e);
          });
      };
      document.addEventListener('touchend', ask, true);
      document.addEventListener('click', ask, true);
    },
  };

  // The screen as it is, a JPEG 900 px high (public/vendor/modern-screenshot.mjs, loaded only now). A slow picture
  // doesn't stop the player: after CAPTURE_MS the window opens without it.
  const CAPTURE_MS = 2500;
  function capture() {
    // One deadline for everything, the module's download included: a stalled download kept every later shake
    // waiting for good (shake.busy)
    return Promise.race([takePicture(), new Promise((resolve) => setTimeout(resolve, CAPTURE_MS + 1500, ''))]);
  }
  async function takePicture() {
    try {
      const { domToJpeg } = await import('/vendor/modern-screenshot.mjs');
      const paper =
        [document.body, document.documentElement]
          .map((e) => getComputedStyle(e).backgroundColor)
          .find((c) => c && c !== 'transparent' && c !== 'rgba(0, 0, 0, 0)') || '#f0f4f8';
      const shot = domToJpeg(document.body, {
        width: window.innerWidth,
        height: window.innerHeight,
        scale: 900 / window.innerHeight,
        quality: 0.7,
        backgroundColor: paper,
        style: { margin: '0', transform: `translate(${-window.scrollX}px, ${-window.scrollY}px)` },
        onCloneEachNode: (n) => {
          if (n.style) {
            n.style.animation = 'none';
            n.style.transition = 'none';
          }
        },
        features: { restoreScrollPosition: true },
        timeout: CAPTURE_MS,
      }).catch((e) => {
        console.log('[native] capture', e);
        return '';
      });
      const url = await Promise.race([shot, new Promise((resolve) => setTimeout(resolve, CAPTURE_MS, ''))]);
      return /^data:image\/jpeg;base64,/.test(url) && url.length < 700000 ? url : '';
    } catch (e) {
      console.log('[native] capture', e);
      return '';
    }
  }

  if (isNative) shake.start();
  // To try the feedback window without a phone: morpionShake() in the browser's console (and the tests).
  window.morpionShake = () => shake.shaken();
  defineSketch();

  if (isNative) {
    cap.addListener('App', 'appUrlOpen', (e) => openLink(e && e.url));
    cap
      .nativePromise('App', 'getLaunchUrl')
      .then((r) => {
        const url = r && r.url;
        if (url && sessionStorage.getItem('launchUrl') !== url) {
          sessionStorage.setItem('launchUrl', url);
          openLink(url);
        }
      })
      .catch(() => {});
  }

  app.ports.nativeOut_.subscribe(async (msg) => {
    if (msg.kind === 'share') {
      share(msg);
      return;
    }
    if (msg.kind === 'keepAwake') {
      keepAwake(!!msg.on);
      return;
    }
    if (!isNative) {
      if (msg.kind === 'status') send({ kind: 'web' });
      return;
    }
    switch (msg.kind) {
      case 'status':
        status(await permission());
        break;
      case 'ask': {
        localStorage.setItem('pushAskedAt', String(Date.now()));
        let push = 'prompt';
        try {
          const r = await cap.nativePromise('PushNotifications', 'requestPermissions');
          push = (r && r.receive) || 'prompt';
        } catch (e) {
          push = await permission();
        }
        status(push);
        break;
      }
      case 'notNow':
        localStorage.setItem('pushNotNow', String(num('pushNotNow') + 1));
        localStorage.setItem('pushAskedAt', String(Date.now()));
        status(await permission());
        break;
      case 'haptic':
        cap.nativePromise('Haptics', 'impact', { style: msg.style || 'MEDIUM' }).catch(() => {});
        break;
      case 'diag':
        send({ kind: 'diag', text: shake.diag() });
        break;
      case 'review':
        review();
        break;
      case 'achievements':
        achievements(msg.earned);
        break;
      case 'showAchievements':
        if (hasGameCenter()) report().then(() => cap.nativePromise('GameCenter', 'show').catch((e) => console.log('[native] game center', e)));
        break;
      case 'appleSignIn': {
        // Apple's sheet; the identity token goes to the server, which has the relay check it
        const op = msg.op || 'in';
        try {
          const r = await cap.nativePromise('AppleSignIn', 'authorize', {});
          if (r && r.identityToken) send({ kind: 'apple', op, token: String(r.identityToken) });
          else send({ kind: 'appleFailed', op, error: 'no token' });
        } catch (e) {
          const code = String((e && (e.code || e.message)) || e || '');
          send({ kind: 'appleFailed', op, error: /cancel/i.test(code) ? 'canceled' : code });
        }
        break;
      }
    }
  });
};

// <morpion-sketch src="data:image/jpeg…" undo-label="…">: the shake's picture, drawn on with a finger (red strokes)
// before sending. Charles, 15/12/2026: « Quand je secoue, je dois pouvoir dessiner sur l'image pour être plus précis
// sur ce qui va pas ». After each stroke it fires "sketch" with the picture and the strokes as one JPEG (data URL,
// under the server's 700000 characters), "" once every stroke is undone. Its own shadow DOM: Elm never sees inside.
function defineSketch() {
  if (customElements.get('morpion-sketch')) return;
  const MAX = 700000;
  class Sketch extends HTMLElement {
    static get observedAttributes() {
      return ['src', 'undo-label'];
    }
    constructor() {
      super();
      const root = this.attachShadow({ mode: 'open' });
      root.innerHTML =
        '<style>' +
        ':host{display:block;text-align:center}' +
        'canvas{display:block;margin:0 auto;max-width:100%;max-height:48vh;border-radius:8px;touch-action:none;' +
        'cursor:crosshair;box-shadow:0 0 0 1px rgba(127,127,127,.5)}' +
        'button{margin-top:8px;font:inherit;font-size:.85em;padding:6px 12px;border-radius:8px;' +
        'border:1px solid rgba(127,127,127,.5);background:transparent;color:inherit;cursor:pointer}' +
        'button[hidden]{display:none}' +
        '</style><canvas></canvas><button type="button" hidden></button>';
      this.canvas = root.querySelector('canvas');
      this.undo = root.querySelector('button');
      this.image = null;
      this.strokes = [];
      this.current = null;
      this.undo.addEventListener('click', () => {
        this.strokes.pop();
        this.paint();
        this.emit();
      });
      const c = this.canvas;
      c.addEventListener('pointerdown', (e) => this.down(e));
      c.addEventListener('pointermove', (e) => this.move(e));
      c.addEventListener('pointerup', () => this.up());
      c.addEventListener('pointercancel', () => this.up());
    }
    attributeChangedCallback(name, old, value) {
      if (name === 'undo-label') this.undo.textContent = value || '↶';
      else if (name === 'src' && value !== old) this.load(value);
    }
    load(src) {
      this.image = null;
      this.strokes = [];
      this.current = null;
      if (!src) return;
      const img = new Image();
      img.onload = () => {
        if (this.getAttribute('src') !== src) return;
        this.image = img;
        this.canvas.width = img.naturalWidth;
        this.canvas.height = img.naturalHeight;
        this.paint();
      };
      img.src = src;
    }
    at(e) {
      const r = this.canvas.getBoundingClientRect();
      return [((e.clientX - r.left) * this.canvas.width) / r.width, ((e.clientY - r.top) * this.canvas.height) / r.height];
    }
    down(e) {
      if (!this.image) return;
      e.preventDefault();
      try {
        this.canvas.setPointerCapture(e.pointerId);
      } catch (_) {}
      this.current = [this.at(e)];
      this.strokes.push(this.current);
      this.paint();
    }
    move(e) {
      if (!this.current) return;
      e.preventDefault();
      const all = typeof e.getCoalescedEvents === 'function' ? e.getCoalescedEvents() : [];
      for (const p of all.length ? all : [e]) this.current.push(this.at(p));
      this.paint();
    }
    up() {
      if (!this.current) return;
      this.current = null;
      this.emit();
    }
    paint() {
      if (!this.image) return;
      const g = this.canvas.getContext('2d');
      g.drawImage(this.image, 0, 0);
      g.strokeStyle = '#ff1744';
      g.lineWidth = Math.max(5, this.canvas.height / 110);
      g.lineCap = 'round';
      g.lineJoin = 'round';
      for (const s of this.strokes) {
        g.beginPath();
        g.moveTo(s[0][0], s[0][1]);
        if (s.length === 1) g.lineTo(s[0][0] + 0.1, s[0][1]);
        for (const p of s.slice(1)) g.lineTo(p[0], p[1]);
        g.stroke();
      }
      this.undo.hidden = this.strokes.length === 0;
    }
    emit() {
      let url = '';
      if (this.strokes.length) {
        for (const q of [0.7, 0.55, 0.4]) {
          url = this.canvas.toDataURL('image/jpeg', q);
          if (url.length < MAX) break;
        }
        if (url.length >= MAX) url = '';
      }
      this.dispatchEvent(new CustomEvent('sketch', { detail: url }));
    }
  }
  customElements.define('morpion-sketch', Sketch);
}
