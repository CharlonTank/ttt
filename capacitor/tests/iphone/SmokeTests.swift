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

    // MARK: - Helpers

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
