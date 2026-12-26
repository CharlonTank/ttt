import UIKit
import Capacitor
import AuthenticationServices
import GameKit
import WebKit

@UIApplicationMain
class AppDelegate: UIResponder, UIApplicationDelegate {

    var window: UIWindow?

    func application(_ application: UIApplication, didFinishLaunchingWithOptions launchOptions: [UIApplication.LaunchOptionsKey: Any]?) -> Bool {
        // Override point for customization after application launch.
        return true
    }

    func applicationWillResignActive(_ application: UIApplication) {
        // Sent when the application is about to move from active to inactive state. This can occur for certain types of temporary interruptions (such as an incoming phone call or SMS message) or when the user quits the application and it begins the transition to the background state.
        // Use this method to pause ongoing tasks, disable timers, and invalidate graphics rendering callbacks. Games should use this method to pause the game.
    }

    func applicationDidEnterBackground(_ application: UIApplication) {
        // Use this method to release shared resources, save user data, invalidate timers, and store enough application state information to restore your application to its current state in case it is terminated later.
        // If your application supports background execution, this method is called instead of applicationWillTerminate: when the user quits.
    }

    func applicationWillEnterForeground(_ application: UIApplication) {
        // Called as part of the transition from the background to the active state; here you can undo many of the changes made on entering the background.
    }

    func applicationDidBecomeActive(_ application: UIApplication) {
        // Restart any tasks that were paused (or not yet started) while the application was inactive. If the application was previously in the background, optionally refresh the user interface.
    }

    func applicationWillTerminate(_ application: UIApplication) {
        // Called when the application is about to terminate. Save data if appropriate. See also applicationDidEnterBackground:.
    }

    // The PushNotifications plugin gets the APNs device token through these two
    func application(_ application: UIApplication, didRegisterForRemoteNotificationsWithDeviceToken deviceToken: Data) {
        NotificationCenter.default.post(name: .capacitorDidRegisterForRemoteNotifications, object: deviceToken)
    }

    func application(_ application: UIApplication, didFailToRegisterForRemoteNotificationsWithError error: Error) {
        NotificationCenter.default.post(name: .capacitorDidFailToRegisterForRemoteNotifications, object: error)
    }

    func application(_ app: UIApplication, open url: URL, options: [UIApplication.OpenURLOptionsKey: Any] = [:]) -> Bool {
        // Called when the app was launched with a url. Feel free to add additional processing here,
        // but if you want the App API to support tracking app url opens, make sure to keep this call
        return ApplicationDelegateProxy.shared.application(app, open: url, options: options)
    }

    func application(_ application: UIApplication, continue userActivity: NSUserActivity, restorationHandler: @escaping ([UIUserActivityRestoring]?) -> Void) -> Bool {
        // Called when the app was launched with an activity, including Universal Links.
        // Feel free to add additional processing here, but if you want the App API to support
        // tracking app url opens, make sure to keep this call
        return ApplicationDelegateProxy.shared.application(application, continue: userActivity, restorationHandler: restorationHandler)
    }

}

/// The bridge of Main.storyboard, with Morpion's own plugins: a plugin kept in the app (not an npm package) is
/// registered here (Capacitor 8).
class MorpionBridgeViewController: CAPBridgeViewController {
    private var fakeShakes: Timer?

    override open func capacitorDidLoad() {
        bridge?.registerPluginInstance(AppleSignInPlugin())
        bridge?.registerPluginInstance(GameCenterPlugin())
        bridge?.registerPluginInstance(OfflineGamePlugin())
    }

    /// The iPhone test (capacitor/tests/iphone/SmokeTests.swift, test3) launches the app with -MorpionFakeShake: a
    /// simulator has no accelerometer, so every 6 s the page gets a phone at rest then four jolts of 3.5 g, through
    /// its own shake detection (elm-pkg-js/native.js: motion permission asked at a touch, jolts, picture, window).
    /// Without the argument (every real launch) nothing of this runs.
    override open func viewDidAppear(_ animated: Bool) {
        super.viewDidAppear(animated)
        // The iPhone test (tests/iphone/run.sh) also asks for the app's own copy with the network on:
        // -MorpionOwnCopy SECONDS after the opening
        if ProcessInfo.processInfo.arguments.contains("-MorpionOwnCopy") {
            DispatchQueue.main.asyncAfter(deadline: .now() + UserDefaults.standard.double(forKey: "MorpionOwnCopy")) { [weak self] in
                _ = (self?.bridge?.plugin(withName: "OfflineGame") as? OfflineGamePlugin)?.showCopy()
            }
        }
        guard ProcessInfo.processInfo.arguments.contains("-MorpionFakeShake"), fakeShakes == nil else { return }
        fakeShakes = Timer.scheduledTimer(withTimeInterval: 6, repeats: true) { [weak self] _ in
            self?.bridge?.webView?.evaluateJavaScript(MorpionBridgeViewController.fakeShake)
        }
    }

    static let fakeShake = """
        (function () {
          function motion(g) {
            var e = new Event('devicemotion');
            Object.defineProperty(e, 'accelerationIncludingGravity', { value: { x: 0, y: -9.81 * g, z: 0 } });
            window.dispatchEvent(e);
          }
          for (var i = 0; i < 30; i++) motion(1);
          [0, 150, 300, 450].forEach(function (d) { setTimeout(function () { motion(3.5); }, d); });
        })();
        """
}

/// Sign in with Apple, as in Tamalou (owner, 15/12/2026: « je veux comme @tamalou une connection Apple »): Apple's
/// own sheet (Face ID or the Apple ID password) gives an identity token; the server has the relay check it
/// (push/src/index.ts, POST /apple) and links Apple's stable id to one account (src/Accounts.elm).
/// From the page: Capacitor.nativePromise('AppleSignIn', 'authorize') → { identityToken, user }; a sheet the
/// player closes rejects with the code "canceled". Nothing of AuthenticationServices runs before the first tap.
@objc(AppleSignInPlugin)
public class AppleSignInPlugin: CAPPlugin, CAPBridgedPlugin, ASAuthorizationControllerDelegate,
    ASAuthorizationControllerPresentationContextProviding
{
    public let identifier = "AppleSignInPlugin"
    public let jsName = "AppleSignIn"
    public let pluginMethods: [CAPPluginMethod] = [
        CAPPluginMethod(name: "authorize", returnType: CAPPluginReturnPromise)
    ]
    private var pending: CAPPluginCall?

    @objc func authorize(_ call: CAPPluginCall) {
        DispatchQueue.main.async {
            if let previous = self.pending {
                previous.reject("replaced by a newer request", "canceled")
            }
            self.pending = call
            let request = ASAuthorizationAppleIDProvider().createRequest()
            request.requestedScopes = []
            let controller = ASAuthorizationController(authorizationRequests: [request])
            controller.delegate = self
            controller.presentationContextProvider = self
            controller.performRequests()
        }
    }

    public func presentationAnchor(for controller: ASAuthorizationController) -> ASPresentationAnchor {
        return bridge?.webView?.window ?? ASPresentationAnchor()
    }

    public func authorizationController(
        controller: ASAuthorizationController, didCompleteWithAuthorization authorization: ASAuthorization
    ) {
        guard let call = pending else { return }
        pending = nil
        guard let credential = authorization.credential as? ASAuthorizationAppleIDCredential,
            let data = credential.identityToken,
            let token = String(data: data, encoding: .utf8)
        else {
            call.reject("Apple gave no identity token", "failed")
            return
        }
        call.resolve(["identityToken": token, "user": credential.user])
    }

    public func authorizationController(controller: ASAuthorizationController, didCompleteWithError error: Error) {
        guard let call = pending else { return }
        pending = nil
        if let failure = error as? ASAuthorizationError, failure.code == .canceled {
            call.reject("canceled", "canceled")
        } else {
            call.reject(error.localizedDescription, "failed")
        }
    }
}

/// Game Center, as in Tamalou: the player's sign-in, the achievements (src/Achievements.elm says what was earned) and
/// Game Center's own page of them. Nothing of GameKit runs before the page asks, which it does once the player has
/// earned something, or taps « Mes succès » in their profile (elm-pkg-js/native.js).
/// From the page: authenticate → { player } (gamePlayerID, "" when nobody is signed in); report({ items: [{ id,
/// percent }] }); show.
@objc(GameCenterPlugin)
public class GameCenterPlugin: CAPPlugin, CAPBridgedPlugin {
    public let identifier = "GameCenterPlugin"
    public let jsName = "GameCenter"
    public let pluginMethods: [CAPPluginMethod] = [
        CAPPluginMethod(name: "authenticate", returnType: CAPPluginReturnPromise),
        CAPPluginMethod(name: "report", returnType: CAPPluginReturnPromise),
        CAPPluginMethod(name: "show", returnType: CAPPluginReturnPromise),
    ]
    private var waiting: [CAPPluginCall] = []
    private var asked = false

    @objc func authenticate(_ call: CAPPluginCall) {
        DispatchQueue.main.async {
            let me = GKLocalPlayer.local
            if me.isAuthenticated {
                call.resolve(["player": me.gamePlayerID])
                return
            }
            // GameKit keeps the handler for the whole life of the app: set once, it answers again when the player
            // signs in later, in the sheet or in the iPhone's settings
            if self.asked {
                call.resolve(["player": ""])
                return
            }
            self.asked = true
            self.waiting.append(call)
            me.authenticateHandler = { [weak self] sheet, error in
                guard let self = self else { return }
                if let sheet = sheet {
                    self.bridge?.viewController?.present(sheet, animated: true)
                    return
                }
                if let error = error { CAPLog.print("[GameCenter]", error.localizedDescription) }
                let player = GKLocalPlayer.local.isAuthenticated ? GKLocalPlayer.local.gamePlayerID : ""
                self.waiting.forEach { $0.resolve(["player": player]) }
                self.waiting = []
            }
        }
    }

    @objc func report(_ call: CAPPluginCall) {
        let items = (call.getArray("items") ?? []).compactMap { $0 as? JSObject }
        let achievements: [GKAchievement] = items.compactMap { item in
            guard let id = item["id"] as? String, let percent = item["percent"] as? NSNumber else { return nil }
            let achievement = GKAchievement(identifier: id)
            achievement.percentComplete = percent.doubleValue
            achievement.showsCompletionBanner = true
            return achievement
        }
        GKAchievement.report(achievements) { error in
            if let error = error {
                call.reject(error.localizedDescription, "failed")
            } else {
                call.resolve()
            }
        }
    }

    @objc func show(_ call: CAPPluginCall) {
        DispatchQueue.main.async {
            guard GKLocalPlayer.local.isAuthenticated else {
                call.reject("nobody is signed in to Game Center", "signedOut")
                return
            }
            GKAccessPoint.shared.trigger(state: .achievements) {}
            call.resolve()
        }
    }
}

/// The game without internet, even the first time the app is opened (Charles, 26/12/2026). When the site can't be
/// reached and its service worker has kept nothing, Capacitor goes to offline.html (« No connection »): the copy of
/// the game inside the app (www/game.html, made by capacitor/embed.mjs) is shown instead, under the site's address.
/// If the copy is missing or fails to open, offline.html shows as before.
@objc(OfflineGamePlugin)
public class OfflineGamePlugin: CAPPlugin, CAPBridgedPlugin {
    public let identifier = "OfflineGamePlugin"
    public let jsName = "OfflineGame"
    public let pluginMethods: [CAPPluginMethod] = []
    private var shownAt = Date.distantPast
    private var shownAgain = false

    override public func shouldOverrideLoad(_ navigationAction: WKNavigationAction) -> NSNumber? {
        guard let asked = navigationAction.request.url, asked == bridge?.config.errorPathURL else { return nil }
        // Asked just after the copy was shown: it interrupted a page still loading, and Capacitor, turning to
        // offline.html for that, dropped the copy as well. Shown once more; if that fails too, offline.html
        let again = Date().timeIntervalSince(shownAt) < 3
        if again && shownAgain { return nil }
        shownAgain = again
        return showCopy() ? true : nil
    }

    func showCopy() -> Bool {
        guard let bridge = bridge,
              let file = Bundle.main.url(forResource: "game", withExtension: "html", subdirectory: "public"),
              let game = try? String(contentsOf: file, encoding: .utf8) else { return false }
        shownAt = Date()
        let site = URLRequest(url: bridge.config.serverURL)
        DispatchQueue.main.async { [weak self] in
            CAPLog.print("[OfflineGame] the app's own copy")
            _ = self?.bridge?.webView?.loadSimulatedRequest(site, responseHTML: game)
        }
        return true
    }
}
