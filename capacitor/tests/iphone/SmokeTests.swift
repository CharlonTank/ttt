import XCTest

/// Ultimate Morpion in a real iOS simulator, with real touches, against the production server
/// (morpion.lamdera.app, loaded by the app's WKWebView). Run by capacitor/tests/iphone/run.sh, on a Mac or on
/// GitHub's macOS runner (.github/workflows/iphone-test.yml), before every TestFlight upload.
final class SmokeTests: XCTestCase {
    let app = XCUIApplication(bundleIdentifier: "app.charlon.morpion")

    override func setUp() {
        continueAfterFailure = false
    }

    override func tearDown() {
        if testRun?.hasSucceeded == false {
            let tree = XCTAttachment(string: app.debugDescription)
            tree.name = "screen tree at the end of \(name)"
            tree.lifetime = .keepAlways
            add(tree)
        }
        let shot = XCTAttachment(screenshot: XCUIScreen.main.screenshot())
        shot.name = "end of \(name)"
        shot.lifetime = .keepAlways
        add(shot)
    }

    /// The guest keeps its name and rating when the app is closed and opened again (the session cookie survives).
    func test1GuestKeptAcrossLaunches() throws {
        app.launch()
        let first = try guestChip()
        app.terminate()
        app.launch()
        XCTAssertEqual(try guestChip(), first, "a new guest after a relaunch (profile chip changed): the session cookie was lost")
    }

    /// An online game against whoever the server finds (a bot within seconds): wait for our turn, play a move, see
    /// the opponent answer (a round trip through the server), then forfeit.
    func test2OnlineMove() throws {
        app.launch()
        _ = try guestChip()
        let play = app.buttons.matching(NSPredicate(format: "label MATCHES %@", "^\\W*(Play|Jouer)$")).firstMatch
        XCTAssertTrue(play.waitForExistence(timeout: 10), "no Play button on the home screen")
        play.tap()
        let ours = app.staticTexts.matching(NSPredicate(format: "label BEGINSWITH %@ OR label BEGINSWITH %@", "It's your turn", "À toi de jouer")).firstMatch
        XCTAssertTrue(ours.waitForExistence(timeout: 60), "no online game, or never our turn")
        let cell = app.buttons.matching(NSPredicate(format: "label BEGINSWITH 'cell '")).firstMatch
        XCTAssertTrue(cell.waitForExistence(timeout: 5), "our turn, but no playable cell")
        cell.tap()
        XCTAssertTrue(waitUntil(10) { !ours.exists }, "our move was not taken")
        XCTAssertTrue(ours.waitForExistence(timeout: 60), "the opponent never answered")
        let forfeit = app.buttons.matching(NSPredicate(format: "label == 'Forfeit' OR label == 'Abandonner'")).firstMatch
        if forfeit.exists {
            forfeit.tap()
            let confirm = app.buttons.matching(NSPredicate(format: "label == 'Confirm forfeit' OR label == %@", "Confirmer l'abandon")).firstMatch
            if confirm.waitForExistence(timeout: 3) { confirm.tap() }
        }
    }

    /// Shaking the phone opens "Report a problem" with a picture of the screen to draw on (Charles, 15/12/2026). The
    /// app fakes the motion (-MorpionFakeShake, AppDelegate.swift): the page's own detection, after the motion
    /// permission it asks for at the first touch, takes the picture and opens the window.
    func test3ShakeOpensFeedback() throws {
        app.launchArguments = ["-MorpionFakeShake"]
        app.launch()
        _ = try guestChip()
        // A touch somewhere harmless: the page asks iOS for the motion during one
        app.staticTexts.matching(NSPredicate(format: "label == 'Ultimate Morpion' OR label == 'Ultimate Tic Tac Toe'")).firstMatch.tap()
        let title = app.staticTexts.matching(NSPredicate(format: "label == 'Signaler un problème' OR label == 'Report a problem'")).firstMatch
        XCTAssertTrue(title.waitForExistence(timeout: 40), "no feedback window after the shake")
        let draw = app.staticTexts.matching(NSPredicate(format: "label BEGINSWITH 'Dessine sur la capture' OR label BEGINSWITH 'Draw on the screenshot'")).firstMatch
        XCTAssertTrue(draw.waitForExistence(timeout: 5), "the feedback window opened without the picture of the screen")
        let cancel = app.buttons.matching(NSPredicate(format: "label == 'Annuler' OR label == 'Cancel'")).firstMatch
        if cancel.exists { cancel.tap() }
    }

    /// Two people on one phone take turns (O could never play), and a double tap does not zoom the page (Charles,
    /// 25/12/2026). The board's width is the same before and after two quick taps.
    func test4SharedPhoneAndNoZoom() throws {
        app.launch()
        _ = try guestChip()
        try openSharedPhoneGame()
        let cells = app.buttons.matching(NSPredicate(format: "label BEGINSWITH 'cell '"))
        for move in 1...4 {
            let before = cells.count
            XCTAssertGreaterThan(before, 0, "nobody can play move \(move)")
            cells.firstMatch.tap()
            XCTAssertTrue(waitUntil(5) { cells.count != before && cells.count > 0 }, "move \(move) was not taken")
        }
        let title = app.staticTexts.matching(NSPredicate(format: "label CONTAINS 'avec un ami' OR label CONTAINS[c] 'with a friend' OR label CONTAINS[c] 'with friend'")).firstMatch
        XCTAssertTrue(title.waitForExistence(timeout: 5), "no title over the board")
        let width = title.frame.width
        title.doubleTap()
        Thread.sleep(forTimeInterval: 1)
        XCTAssertEqual(title.frame.width, width, accuracy: 1, "a double tap zoomed the page")
    }

    /// No network at all (run.sh takes the runner's away): the game still opens and two people play on the phone. Run
    /// twice: once the other tests have opened the app (the site's service worker kept the game), then for an app just
    /// installed and never opened (its own copy, www/game.html: Charles, 26/12/2026, « No connection »).
    /// Skipped unless run.sh says so (-only-testing), as the next one.
    func testOfflineGameOpens() throws {
        app.launch()
        try openSharedPhoneGame()
        let cells = app.buttons.matching(NSPredicate(format: "label BEGINSWITH 'cell '"))
        XCTAssertTrue(cells.firstMatch.waitForExistence(timeout: 10), "no board without internet")
        cells.firstMatch.tap()
        XCTAssertTrue(waitUntil(5) { cells.count > 0 && cells.count < 81 }, "the move was not taken")
    }

    /// An app just installed, opened without internet; the network comes back while it is open (run.sh gives it back
    /// once it reads the line printed here): the server answers, without the app being closed.
    func testOfflineThenNetworkBack() throws {
        app.launch()
        let offline = app.buttons.matching(NSPredicate(format: "label == 'Jouer hors ligne avec un ami' OR label == 'Play offline with a friend'")).firstMatch
        XCTAssertTrue(offline.waitForExistence(timeout: 30), "the game did not open without internet")
        XCTAssertNil(chip(), "a name and a rating without internet: the network was not cut")
        print("[iphone] ready for the network")
        XCTAssertTrue(waitUntil(120) { self.chip() != nil }, "the network is back, the server never answered")
    }

    // MARK: - Helpers

    func openSharedPhoneGame() throws {
        let button = app.buttons.matching(NSPredicate(format: "label == 'Jouer hors ligne avec un ami' OR label == 'Play offline with a friend'")).firstMatch
        XCTAssertTrue(button.waitForExistence(timeout: 30), "no « Play offline with a friend » button on the home screen")
        button.tap()
        XCTAssertTrue(app.buttons.matching(NSPredicate(format: "label BEGINSWITH 'cell '")).firstMatch.waitForExistence(timeout: 10), "no board")
    }

    /// The profile chip at the top of the home screen ("🌱 laura89 1500?"), shown once the server has answered:
    /// its whole label, spaces removed. Nothing is played between two reads, so a different label is a different guest.
    func guestChip() throws -> String {
        var label = ""
        XCTAssertTrue(waitUntil(45) {
            label = self.chip() ?? ""
            return !label.isEmpty
        }, "no profile chip (name and rating) on the home screen")
        return label
    }

    func chip() -> String? {
        let withRating = try! NSRegularExpression(pattern: "\\d{3,4}\\??$")
        for button in app.buttons.allElementsBoundByIndex where button.frame.minY < 300 {
            let label = button.label.components(separatedBy: .whitespacesAndNewlines).joined()
            if withRating.firstMatch(in: label, range: NSRange(label.startIndex..., in: label)) != nil { return label }
        }
        return nil
    }

    func waitUntil(_ seconds: TimeInterval, _ ok: () -> Bool) -> Bool {
        let end = Date().addingTimeInterval(seconds)
        while Date() < end {
            if ok() { return true }
            Thread.sleep(forTimeInterval: 0.5)
        }
        return ok()
    }
}
