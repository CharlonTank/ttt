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
      cap.nativePromise('PushNotifications', 'register').catch((e) => console.log('[native] push register failed', e));
    }
  }

  app.ports.nativeOut_.subscribe(async (msg) => {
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
