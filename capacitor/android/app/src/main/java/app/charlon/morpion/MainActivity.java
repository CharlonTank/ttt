package app.charlon.morpion;

import android.os.Bundle;
import android.os.SystemClock;
import android.webkit.CookieManager;
import android.webkit.WebResourceError;
import android.webkit.WebResourceRequest;
import android.webkit.WebView;
import com.getcapacitor.BridgeActivity;
import com.getcapacitor.BridgeWebViewClient;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;

public class MainActivity extends BridgeActivity {

    private long shownAt = -10000;

    // The game without internet, even the first time the app is opened (Charles, 26/12/2026, on his iPhone). When the
    // site can't be reached and its service worker has kept nothing, Capacitor goes to offline.html (« No
    // connection »): the copy of the game inside the app (www/game.html, made by capacitor/embed.mjs) is shown
    // instead, under the site's address. If the copy is missing or fails to open, offline.html shows as before.
    @Override
    public void onCreate(Bundle savedInstanceState) {
        super.onCreate(savedInstanceState);
        if (getBridge() == null || getBridge().getServerUrl() == null) return;
        final String site = getBridge().getServerUrl() + "/";
        getBridge().setWebViewClient(
            new BridgeWebViewClient(getBridge()) {
                @Override
                public void onReceivedError(WebView view, WebResourceRequest request, WebResourceError error) {
                    boolean ofSite = request.isForMainFrame() && request.getUrl().toString().startsWith(site);
                    String game = ofSite && SystemClock.elapsedRealtime() - shownAt > 3000 ? embeddedGame() : null;
                    if (game == null) {
                        super.onReceivedError(view, request, error);
                        return;
                    }
                    shownAt = SystemClock.elapsedRealtime();
                    view.loadDataWithBaseURL(site, game, "text/html", "utf-8", site);
                }
            }
        );
    }

    private String embeddedGame() {
        try (InputStream in = getAssets().open("public/game.html")) {
            ByteArrayOutputStream out = new ByteArrayOutputStream();
            byte[] part = new byte[65536];
            for (int n; (n = in.read(part)) > 0; ) out.write(part, 0, n);
            return out.toString("UTF-8");
        } catch (IOException e) {
            return null;
        }
    }

    // The player is the Lamdera session cookie. The WebView writes cookies to disk only every
    // ~30 s: write them as soon as the app leaves the screen, or a player whose app is then
    // killed (swiped away, low memory) would come back as a new guest.
    @Override
    public void onPause() {
        super.onPause();
        CookieManager.getInstance().flush();
    }
}
