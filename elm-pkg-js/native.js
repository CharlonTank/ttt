// The iPhone and Android app (capacitor/) loads this site in its web view and injects window.Capacitor, whose
// nativePromise / addListener reach the plugins without bundling @capacitor/core. See src/Native.elm.
exports.init = async function (app) {
  const cap = window.Capacitor;
  const isNative = !!(cap && typeof cap.isNativePlatform === 'function' && cap.isNativePlatform() && cap.nativePromise);
  const send = (value) => app.ports.nativeIn_.send(value);
  const num = (key) => Number(localStorage.getItem(key) || '0') || 0;
  let listening = false;

  function listen() {
    if (listening) return;
    listening = true;
    cap.addListener('PushNotifications', 'registration', (t) => send({ kind: 'pushToken', token: String((t && t.value) || '') }));
    cap.addListener('PushNotifications', 'registrationError', (e) => console.log('[native] push registration error', e));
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

  function status(push) {
    send({ kind: 'native', platform: cap.getPlatform(), push: push, notNow: num('pushNotNow'), askedAt: num('pushAskedAt') });
    if (push === 'granted') {
      listen();
      channel().then(() =>
        cap.nativePromise('PushNotifications', 'register').catch((e) => console.log('[native] push register failed', e)),
      );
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
    }
  });
};
