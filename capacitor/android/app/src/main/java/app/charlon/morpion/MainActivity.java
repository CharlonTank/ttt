package app.charlon.morpion;

import android.webkit.CookieManager;
import com.getcapacitor.BridgeActivity;

public class MainActivity extends BridgeActivity {

    // The player is the Lamdera session cookie. The WebView writes cookies to disk only every
    // ~30 s: write them as soon as the app leaves the screen, or a player whose app is then
    // killed (swiped away, low memory) would come back as a new guest.
    @Override
    public void onPause() {
        super.onPause();
        CookieManager.getInstance().flush();
    }
}
