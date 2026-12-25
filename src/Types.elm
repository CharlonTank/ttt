module Types exposing (..)

import Browser exposing (UrlRequest)
import Effect.Browser.Navigation exposing (Key)
import Effect.Http
import Effect.Lamdera exposing (ClientId, SessionId)
import Effect.Time
import I18n exposing (Language(..), Translation, languageToString)
import Id exposing (GameId(..), Id(..), UserId)
import Lamdera.Json as Json
import LocalStorage exposing (LocalStorage)
import Random
import Rating exposing (Rating)
import SeqDict as Dict exposing (SeqDict)
import Theme exposing (..)
import Tutorial.Types exposing (TutorialStep)
import Url exposing (Url)


type PlayerSide
    = X
    | O


type CellState
    = Empty
    | Filled PlayerSide


type alias SmallBoard =
    { cells : List CellState
    , winner : Maybe PlayerSide
    }


type alias Move =
    { boardIndex : Int
    , cellIndex : Int
    }


type BotDifficulty
    = Easy
    | Medium
    | Hard
    | Elite


type GameMode
    = WithFriend
    | WithBot BotDifficulty
    | OnlineGameMode


type Route
    = HomeRoute
    | GameRoute GameMode
    | AdminRoute
    | TutorialRoute
    | AccountRoute
    | LeaderboardRoute
    | MyGamesRoute
    | ReplayRoute (Id GameId)
    | FriendsRoute
    | TournamentRoute


type GameResult
    = Won
    | Lost
    | Draw


type AccountMode
    = CreateAccountMode
    | LoginMode


type AccountOp
    = OpRegister
    | OpLogin
    | OpLogout
    | OpDelete
    | OpRename
    | OpApple
    | OpSetPassword


{-| Sign in with Apple, in the iPhone app (as in Tamalou, owner 15/12/2026: « je
veux comme @tamalou une connection Apple »). AppleIn: the account holding this
Apple id, else this device's account gets it, else this guest becomes an
account reached with Apple. AppleDelete: a fresh token of the account's own
Apple id erases an account that has no password.
-}
type AppleOp
    = AppleIn
    | AppleDelete


type AccountError
    = NameTaken
    | BadName
    | BadPassword
    | WrongCredentials
    | Locked
    | Busy
    | AlreadySignedIn
    | NotSignedIn
      -- Apple's token could not be checked (or the relay is not set)
    | AppleFailed
      -- this account holds another Apple id
    | OtherApple
      -- this Apple id belongs to another account (sign out, then in with Apple)
    | AppleElsewhere


type alias AccountForm =
    { mode : AccountMode
    , name : String
    , password : String
    , passwordVisible : Bool
    , waiting : Bool
    , error : Maybe AccountError
    , confirmDelete : Bool
    , renaming : Maybe String
    }


type alias FrontendModel =
    { key : Effect.Browser.Navigation.Key
    , route : Route
    , localStorage : LocalStorage
    , seed : Maybe Random.Seed
    , me : Maybe MyProfile
    , accountForm : AccountForm
    , leaderboard : Maybe Leaderboard
    , now : Effect.Time.Posix
    , rulesModalVisible : Bool
    , frClickCount : Int
    , debuggerVisible : Bool
    , debuggerPosition : Position
    , isDraggingDebugger : Bool
    , dragOffset : Position
    , debuggerSize : Size
    , isResizingDebugger : Bool
    , selectedDifficulty : Maybe BotDifficulty
    , showAbandonConfirm : Bool
    , tutorialState : Maybe TutorialStep
    , botDifficultyMenuOpen : Bool
    , inMatchmaking : Bool
    , isLoading : Bool
    , backendModel : Maybe BackendModel
    , frontendGame : Maybe FrontendGame
    , native : Maybe NativeInfo
    , pushPrompt : Bool
    , challenge : ChallengeView
    , linkCopied : Bool
    , playerCard : Maybe PlayerCard
    , feedback : Maybe FeedbackForm
    , updateDismissed : Bool
    , admin : Maybe AdminView
    , adminTrustInput : String
    , adminShots : SeqDict Int String
    , myGames : Maybe (List GameSummary)
    , replay : ReplayPage
    , friends : Maybe FriendsList
    , friendSearch : String
    , playersFound : Maybe (List FriendRow) -- Nothing: the server has not answered yet
    , tournament : TournamentPage
    }


{-| Shaking the phone (or "Report a problem" in My profile): what went wrong,
in the player's words, with a picture of the screen taken at the shake.
`shot` is a JPEG data URL, or "" (a browser has no native screenshot);
`sketch`: the same with what the player drew on it (morpion-sketch, in
native.js), "" while nothing is drawn.
-}
type alias FeedbackForm =
    { text : String
    , shot : String
    , sketch : String
    , motion : String
    , step : FeedbackStep
    }


type FeedbackStep
    = FeedbackWriting
    | FeedbackSending
    | FeedbackSent


{-| What the server keeps of a feedback. `trusted`: the player is an admin or
on the admins' trusted list, so the developer's Claude session is woken at once
(scripts/retours.py); the others only reach Charles on Telegram.
-}
type alias Feedback =
    { id : Int
    , from : PlayerKey
    , name : String
    , text : String
    , context : String
    , trusted : Bool
    , hasShot : Bool
    , at : Effect.Time.Posix
    }


{-| A feedback as the admin page shows it: no session id leaves the server. -}
type alias FeedbackRow =
    { id : Int
    , name : String
    , signedIn : Bool
    , text : String
    , context : String
    , trusted : Bool
    , hasShot : Bool
    , at : Effect.Time.Posix
    }


{-| The admin page, sent only to an admin's session (Feedback.isAdmin). -}
type alias AdminView =
    { accounts : Int
    , guests : Int
    , connected : Int
    , liveGames : Int
    , feedbacks : List FeedbackRow
    , trusted : List TrustedPlayer
    , notice : String
    }


type alias TrustedPlayer =
    { id : String
    , name : String
    }


{-| Another player's card, opened by tapping their name (the opponent, the
results, the leaderboard): Report and Block, as in Tamalou (App Store
guideline 1.2). `ref` is the player's public reference (Ladder.refOf).
-}
type alias PlayerCard =
    { ref : String
    , name : String
    , rating : Rating
    , step : PlayerCardStep

    -- Asked when the card opens
    , details : Maybe PlayerDetails
    }


{-| What a player's card shows of them. `against`: my own games against them, counted from my side.
-}
type alias PlayerDetails =
    { ref : String
    , rating : Rating
    , games : Int
    , wins : Int
    , draws : Int
    , losses : Int
    , xp : Int
    , curve : List CurvePoint
    , against : Against
    }


type alias Against =
    { wins : Int
    , draws : Int
    , losses : Int
    }


type PlayerCardStep
    = CardMain
    | CardReasons
    | CardReported


type ReportReason
    = OffensiveName
    | Cheating
    | OtherReason


{-| A player I blocked: never paired with me again by the ladder. -}
type alias BlockedPlayer =
    { ref : String
    , name : String
    }


type alias Report =
    { from : PlayerKey
    , fromName : String
    , target : PlayerKey
    , name : String
    , reason : ReportReason
    , at : Effect.Time.Posix
    }


{-| Inside the iPhone or Android app (Capacitor), what the device says: its
platform, whether notifications are allowed, and how often the player said
"Not now" to our own question (and when we last asked, ms).
-}
type alias NativeInfo =
    { platform : String
    , push : PushPermission
    , notNow : Int
    , askedAt : Int
    , app : NativeApp
    , apple : Bool
    , gameCenter : Bool
    }


{-| The installed app itself: its version ("1.0"), build number and channel:
"store" (App Store, TestFlight, Google Play), "adhoc" (the iPhone install link
for friends), as its build wrote it in the web view's user agent
(capacitor.config.json appendUserAgent, "MorpionApp/<channel>"); "store" for the
builds made before that.
-}
type alias NativeApp =
    { version : String
    , build : Int
    , channel : String
    }


type PushPermission
    = PushPrompt
    | PushGranted
    | PushDenied


type NativeEvent
    = NativeWeb
    | NativeStatus NativeInfo
    | NativePushToken String
    | NativePushOpened String
    | NativeCopied
    | NativeShake String
    | NativeDiag String
    | NativeApple AppleOp String
    | NativeAppleFailed AppleOp String
    | NativeUnknown


{-| A phone that accepted notifications: its APNs token, the APNs server it
belongs to ("prod" for TestFlight and App Store builds) and its language.
-}
type alias PushDevice =
    { token : String
    , env : String
    , language : Language
    , addedAt : Effect.Time.Posix
    }


type alias UserConfig =
    { t : Translation
    , c : Theme
    }


{-| What the board engine (GameLogic.makeMove, Bot) needs. -}
type alias BoardState state =
    { state
        | boards : List SmallBoard
        , currentPlayer : PlayerSide
        , winner : Maybe PlayerSide
        , gameResult : Maybe GameResult
        , activeBoard : Maybe Int
        , lastMove : Maybe Move
    }


type alias Play =
    { boards : List SmallBoard
    , currentPlayer : PlayerSide
    , winner : Maybe PlayerSide
    , gameResult : Maybe GameResult
    , activeBoard : Maybe Int
    , lastMove : Maybe Move
    }


{-| Who sits at a seat: a guest (this device only), an account (any device
signed in to it), or one of the bots that fill the ladder.
-}
type PlayerKey
    = GuestKey SessionId
    | AccountKey String
    | BotKey String


type alias Seat =
    { player : PlayerKey
    , name : String
    , ratingBefore : Rating
    , missedInARow : Int
    }


type EndReason
    = ByBoard
    | ByForfeit
    | ByTimeout
      -- Left before the 4th move: no rating change, not counted
    | ByAbort


type alias XpGain =
    { gained : Int, total : Int }


type alias BackendEnding =
    { winner : Maybe PlayerSide
    , reason : EndReason
    , xAfter : Rating
    , oAfter : Rating
    , at : Effect.Time.Posix

    -- What the game gave each player, and what they have since
    , xXp : XpGain
    , oXp : XpGain
    }


type alias ServerGame =
    { id : Id GameId
    , x : Seat
    , o : Seat
    , play : Play
    , moveHistory : List Move
    , startedAt : Effect.Time.Posix
    , turnDeadline : Effect.Time.Posix
    , ending : Maybe BackendEnding
    , rated : Bool

    -- The tournament it is played in
    , tournament : Maybe TournamentGame
    }


{-| An online game that ended, kept for its players' "My games" and its replay
(module History). `moves`: two digits a move, the small board then the cell.
-}
type alias GameRecord =
    { id : Id GameId
    , endedAt : Effect.Time.Posix
    , x : RecordSeat
    , o : RecordSeat
    , rated : Bool
    , winner : Maybe PlayerSide
    , reason : EndReason
    , moves : String
    }


{-| `name` and `rating` are those of the game's start, `change` the points won
or lost. `listed`: the game is in this player's list. `name` is "" once the
player deleted their account.
-}
type alias RecordSeat =
    { player : PlayerKey
    , name : String
    , rating : Rating
    , change : Int
    , listed : Bool
    }


{-| A row of "My games", as its player sees it. `opponent` is "" for a deleted
account, `change` Nothing for a friendly game.
-}
type alias GameSummary =
    { id : Id GameId
    , opponent : String
    , result : GameResult
    , change : Maybe Int
    , endedAt : Effect.Time.Posix
    }


{-| A kept game sent to one of its players, to be watched again. The seats
carry no reference (`ref` is "").
-}
type alias ReplayGame =
    { id : Id GameId
    , me : SeatView
    , opponent : SeatView
    , selfSide : PlayerSide
    , result : GameResult
    , reason : EndReason
    , change : Maybe Int
    , moves : List Move
    }


type ReplayPage
    = ReplayLoading
      -- Not kept, or not one of my games: the server doesn't say which
    | ReplayMissing
    | ReplayOpen Replay


{-| The replay on the screen: the board after move `currentMoveIndex` (-1: the
empty board), in the fields the board's view needs (FrontendGameState).
-}
type alias Replay =
    { game : ReplayGame
    , playing : Bool
    , boards : List SmallBoard
    , currentPlayer : PlayerSide
    , selfSide : PlayerSide
    , winner : Maybe PlayerSide
    , gameResult : Maybe GameResult
    , activeBoard : Maybe Int
    , lastMove : Maybe Move
    , moveHistory : List Move
    , currentMoveIndex : Int
    }


type ReplayStep
    = FirstPosition
    | PreviousMove
    | NextMove
    | LastPosition


{-| A friend challenge: a link /d/CODE that starts an unrated game with
whoever opens it. When the challenger has left the app, the friend waits
(accepter) and the challenger gets a notification.
-}
type alias Challenge =
    { from : PlayerKey
    , fromName : String
    , createdAt : Effect.Time.Posix
    , accepter : Maybe PlayerKey

    -- An invitation: only this player may answer it (Friends.invite)
    , to : Maybe PlayerKey
    }


{-| Where another player is, as their friends see it.
-}
type Presence
    = PresenceOnline
    | PresencePlaying
    | PresenceAway


{-| A player in the friends' lists or a search. `followed`: I follow them.
-}
type alias FriendRow =
    { ref : String
    , name : String
    , rating : Rating
    , presence : Presence
    , followed : Bool
    }


type alias FriendsList =
    { following : List FriendRow
    , followers : List FriendRow
    }


type ChallengeView
    = NoChallenge
    | MyChallenge String
    | JoiningChallenge String
    | WaitingFor String
    | ChallengeGone ChallengeProblem
      -- I invited this player, no answer yet
    | InvitedPlayer String
      -- This player invites me: the challenge's code, their name
    | InvitedBy String String


type ChallengeProblem
    = ChallengeExpired
    | ChallengeBusy
    | ChallengeDeclined


{-| A tournament (Tournament.Rules) is named by its number: the Unix hour it starts at. A player's row in it.
`since`: when its points last changed, or when the player joined (ms). `sheet`: one character a game, oldest first,
"0".."9" its points, "A".."J" the same doubled.
-}
type alias TournamentRow =
    { points : Int
    , games : Int
    , wins : Int
    , streak : Int
    , since : Int
    , sheet : String
    }


type alias TournamentScore =
    { points : Int
    , doubled : Bool
    }


{-| What a game carries of its tournament. The scores come at its end, unless it does not count (an aborted game, or
one that ended after the tournament).
-}
type alias TournamentGame =
    { number : Int
    , x : Maybe TournamentScore
    , o : Maybe TournamentScore
    }


{-| The same, as one of its players sees it. -}
type alias TournamentMark =
    { number : Int
    , score : Maybe TournamentScore
    }


type alias TournamentSearch =
    { player : PlayerKey
    , botAt : Int
    }


{-| Two bots playing each other in a tournament: only how it ends is worked out, when it ends (ms). -}
type alias TournamentTable =
    { number : Int
    , x : String
    , o : String
    , endsAt : Int
    }


type alias Medals =
    { gold : Int
    , silver : Int
    , bronze : Int
    }


type alias TournamentPlace =
    { place : Int
    , points : Int
    }


{-| A tournament that is over: its podium, and the place of every person who played in it. -}
type alias TournamentPast =
    { number : Int
    , players : Int
    , podium : List { player : PlayerKey, place : Int, points : Int, games : Int }
    , people : SeqDict PlayerKey TournamentPlace
    }


{-| The tournament running, or the next one between two. -}
type alias TournamentState =
    { number : Int
    , rows : SeqDict PlayerKey TournamentRow

    -- Those who signed up were told that it starts soon
    , called : Bool
    , searching : List TournamentSearch

    -- The bots that play it from its start to its last minutes, and when each is ready for a game (ms)
    , regulars : SeqDict String Int
    , tables : List TournamentTable
    , previous : Maybe TournamentPast
    , medals : SeqDict PlayerKey Medals
    }


type alias TournamentLine =
    { place : Int
    , ref : String
    , name : String
    , rating : Rating
    , points : Int
    , games : Int
    , streak : Int
    , sheet : String
    , isMe : Bool
    }


type alias TournamentPodium =
    { number : Int
    , players : Int
    , podium : List TournamentLine
    , me : Maybe TournamentPlace
    }


{-| The tournament as a player sees it. `now`: the server's clock (ms). -}
type alias TournamentView =
    { number : Int
    , now : Int
    , players : Int
    , top : List TournamentLine
    , me : Maybe TournamentLine
    , searching : Bool
    , previous : Maybe TournamentPodium
    , medals : Medals
    , notice : Maybe TournamentNotice
    }


type TournamentNotice
    = TournamentSoon
      -- The one I played is over: its number, my place, how many played
    | TournamentOver Int Int Int


type TournamentOp
    = TournamentInfo
    | TournamentJoin
    | TournamentPlay
    | TournamentStop


{-| What the app keeps of it. `gap`: the server's clock less this device's (ms); `utcOffset`: this device's time zone,
in minutes; `nextAt`: when the next game's search starts by itself, on the result window (ms); the notice goes away
by itself at `until`.
-}
type alias TournamentPage =
    { view : Maybe TournamentView
    , gap : Int
    , utcOffset : Int
    , nextAt : Maybe Int
    , notice : Maybe { what : TournamentNotice, until : Int }
    }


type alias PlayerProfile =
    { name : String
    , rating : Rating
    , games : Int
    , wins : Int
    , draws : Int
    , losses : Int
    , lastSeen : Effect.Time.Posix

    -- Experience (Levels), and the day (Levels.day) it last grew
    , xp : Int
    , xpDay : Int

    -- The rating after each rated game, newest first (Curve)
    , curve : List CurvePoint
    }


{-| `at`: seconds since 1970.
-}
type alias CurvePoint =
    { at : Int
    , rating : Int
    }


type alias PasswordHash =
    { salt : String
    , hash : String
    }


type StoredPassword
    = Salted PasswordHash
      -- Accounts made before v37 (e-mail + unsalted SHA-256); upgraded at the next login
    | LegacySha256 String
      -- An account made with Apple: no password until one is chosen
    | NoPassword


type alias Account =
    { profile : PlayerProfile
    , password : StoredPassword
    , legacyEmail : Maybe String
    , sessions : List SessionId
    }


type alias LoginFailure =
    { count : Int
    , lockedUntil : Effect.Time.Posix
    }


{-| How a bot plays: how far it looks ahead, how often it plays a random legal
move instead, and how long it "thinks".
-}
type alias BotPersona =
    { depth : Int
    , slip : Float
    , paceMinMs : Int
    , paceMaxMs : Int
    }


type alias Bot =
    { profile : PlayerProfile
    , persona : BotPersona
    }


type alias QueueEntry =
    { player : PlayerKey
    , session : SessionId
    , since : Effect.Time.Posix
    , botAt : Effect.Time.Posix
    }


type OfflineOpponent
    = BotOpponent BotDifficulty
    | FriendOpponent


type FrontendGame
    = OnlineGame FrontendOnlineGame
    | OfflineGame FrontendOfflineGame


type alias FrontendGameState state =
    { state
        | boards : List SmallBoard
        , currentPlayer : PlayerSide
        , selfSide : PlayerSide
        , winner : Maybe PlayerSide
        , gameResult : Maybe GameResult
        , activeBoard : Maybe Int
        , lastMove : Maybe Move
        , moveHistory : List Move
        , currentMoveIndex : Int
    }


type alias FrontendOnlineGame =
    { id : Id GameId
    , me : SeatView
    , opponent : SeatView
    , boards : List SmallBoard
    , currentPlayer : PlayerSide
    , selfSide : PlayerSide
    , activeBoard : Maybe Int
    , lastMove : Maybe Move
    , moveHistory : List Move
    , currentMoveIndex : Int
    , winner : Maybe PlayerSide
    , gameResult : Maybe GameResult
    , turnDeadline : Effect.Time.Posix
    , serverNow : Effect.Time.Posix
    , opponentAway : Bool
    , ending : Maybe GameEnding
    , rated : Bool

    -- The game is over and the server kept it: "Watch the game again"
    , replayable : Bool
    , tournament : Maybe TournamentMark
    }


type alias SeatView =
    { name : String
    , rating : Rating
    , ref : String
    }


type alias GameEnding =
    { result : GameResult
    , reason : EndReason
    , ratingBefore : Rating
    , ratingAfter : Rating
    , xpGained : Int
    , xpTotal : Int
    }


type alias FrontendOfflineGame =
    { opponent : OfflineOpponent
    , boards : List SmallBoard
    , currentPlayer : PlayerSide
    , selfSide : PlayerSide
    , activeBoard : Maybe Int
    , lastMove : Maybe Move
    , moveHistory : List Move
    , currentMoveIndex : Int
    , winner : Maybe PlayerSide
    , gameResult : Maybe GameResult
    , botIsPlaying : Bool
    }


type alias MyProfile =
    { name : String
    , rating : Rating
    , games : Int
    , wins : Int
    , draws : Int
    , losses : Int
    , signedIn : Bool
    , rank : Maybe Int
    , blocked : List BlockedPlayer
    , admin : Bool
    , apple : Bool
    , hasPassword : Bool
    , xp : Int
    , curve : List CurvePoint
    }


type alias LeaderboardRow =
    { rank : Int
    , name : String
    , rating : Rating
    , games : Int
    , isMe : Bool
    , ref : String
    }


type alias Leaderboard =
    { top : List LeaderboardRow
    , me : Maybe LeaderboardRow
    }


type alias BackendModel =
    { now : Effect.Time.Posix
    , seed : Random.Seed
    , guests : SeqDict SessionId PlayerProfile
    , accounts : SeqDict String Account
    , signedIn : SeqDict SessionId String
    , loginFailures : SeqDict String LoginFailure
    , bots : SeqDict String Bot
    , queue : List QueueEntry
    , games : SeqDict (Id GameId) ServerGame
    , finishedGames : SeqDict (Id GameId) ServerGame
    , connections : SeqDict SessionId (List ClientId)
    , pushDevices : SeqDict SessionId PushDevice
    , remindersSent : SeqDict PlayerKey Int
    , challenges : SeqDict String Challenge
    , blocks : SeqDict PlayerKey (List BlockedPlayer)
    , reports : List Report
    , feedbacks : List Feedback
    , nextFeedbackId : Int
    , trusted : List String
    , admins : List String
    , appleIds : SeqDict String String

    -- Newest first (History)
    , history : List GameRecord

    -- Who each player follows, newest first (Friends), and when they last invited someone (ms)
    , follows : SeqDict PlayerKey (List PlayerKey)
    , invitedAt : SeqDict PlayerKey Int
    , tournament : TournamentState
    }


type alias Email =
    String


type FrontendMsg
    = UrlClicked Browser.UrlRequest
    | UrlChanged Url
    | NoOp
    | CellClicked Move
    | BotMove
    | RestartGame
    | StartGameWithFriend
    | StartGameWithBot
    | SelectBotDifficulty BotDifficulty
    | StartBotGame BotDifficulty FirstPlayer
    | ReturnToMenu
    | CancelBotDifficulty
    | PlayForMeAgainstTheBotClicked
    | PlayForMeAgainstTheBot
    | ChangeLanguage Language
    | CloseDebugger
    | UndoMove
    | RedoMove
    | ToggleDarkMode
    | ToggleSound
    | ToggleDebugMode
    | ReceivedLocalStorage LocalStorage
    | StartDraggingDebugger Float Float
    | StopDraggingDebugger
    | DragDebugger Float Float
    | StartResizingDebugger
    | StopResizingDebugger
    | ResizeDebugger Float Float
    | ToggleRulesModal
    | StartOnlineGame
    | GotTime Effect.Time.Posix
    | Tick Effect.Time.Posix
    | ShowAbandonConfirm
    | HideAbandonConfirm
    | ConfirmAbandon FrontendGame
    | StartTutorial
    | NextTutorialStep
    | CompleteTutorial
    | LeaveMatchmaking
    | NavigateToAccount
    | NavigateToLeaderboard
    | NavigateToMyGames
    | OpenReplay (Id GameId)
    | LeaveReplay
    | ReplayGoTo ReplayStep
    | ReplayPlayPause
    | ReplayTick Effect.Time.Posix
    | NavigateToFriends
    | UpdateFriendSearch String
    | FollowPlayer String Bool
    | InvitePlayer String
    | AcceptInvite String
    | DeclineInvite String
    | NavigateToTournament
    | TournamentAsked TournamentOp
    | GotUtcOffset Int
    | DismissTournamentNotice
    | LoadingComplete
    | KeyLeft
    | KeyRight
    | TogglePasswordVisibility
    | SetAccountMode AccountMode
    | AccountSubmitted
    | UpdateAccountName String
    | UpdateAccountPassword String
    | LogOut
    | AskDeleteAccount Bool
    | DeleteAccountSubmitted
    | SignInWithApple AppleOp
    | ShowAchievements
    | SetPasswordSubmitted
    | StartRename
    | UpdateRename String
    | RenameSubmitted
    | CancelRename
    | NativeEventReceived NativeEvent
    | PushPromptAnswered Bool
    | CreateChallenge
    | ShareChallenge String
    | CancelChallenge
    | DismissChallenge
    | OpenPlayerCard String String Rating
    | ClosePlayerCard
    | ShowReportReasons
    | ReportPlayer ReportReason
    | BlockPlayer Bool
    | UnblockPlayer String
    | OpenFeedback String
    | UpdateFeedbackText String
    | UpdateFeedbackSketch String
    | SendFeedback
    | CloseFeedback
    | DismissUpdate
    | UpdateAdminTrustInput String
    | AdminTrust String Bool
    | AdminShowShot Int
    | AdminRefresh


type FirstPlayer
    = HumanBegins
    | BotBegins
    | RandomBegins


localStorageToString : LocalStorage -> String
localStorageToString localStorage =
    "language: "
        ++ languageToString localStorage.language
        ++ "\n"
        ++ "userPreference: "
        ++ userPreferenceToString localStorage.userPreference localStorage.systemMode
        ++ "\n"


type ToBackend
    = NoOpToBackend
    | HelloToBackend
    | RequestBackendModelToBackend
    | JoinMatchmakingToBackend
    | LeaveMatchmakingToBackend
    | MakeMoveToBackend (Id GameId) Move
    | AbandonGameToBackend (Id GameId)
    | RegisterToBackend String String
    | LoginToBackend String String
    | LogoutToBackend
    | DeleteAccountToBackend String
    | AppleToBackend AppleOp String
    | SetPasswordToBackend String
    | RenameToBackend String
    | RequestLeaderboardToBackend
    | RequestMyGamesToBackend
    | RequestReplayToBackend (Id GameId)
    | FriendsToBackend
    | SearchPlayersToBackend String
    | PlayerToBackend String
    | FollowToBackend String Bool
    | InviteToBackend String
    | DeclineInviteToBackend String
    | TournamentToBackend TournamentOp
    | RegisterPushToBackend String Language
    | CreateChallengeToBackend
    | CancelChallengeToBackend
    | AcceptChallengeToBackend String
    | ReportPlayerToBackend String ReportReason
    | BlockPlayerToBackend String Bool
    | FeedbackToBackend { text : String, context : String, shot : String }
    | AdminViewToBackend
    | AdminTrustToBackend String Bool
    | AdminShotToBackend Int


type BackendMsg
    = NoOpBackendMsg
    | ClientConnected SessionId ClientId
    | ClientDisconnected SessionId ClientId
    | BackendTick Effect.Time.Posix
    | BotAcceptsDue String
    | BotMoveDue (Id GameId) Int
    | PushAnswered SessionId String (Maybe String)
    | FeedbackShotFetched ClientId Int (Result Effect.Http.Error String)
    | AppleChecked SessionId AppleOp (Result Effect.Http.Error String)


type ToFrontend
    = NoOpToFrontend
    | BackendModelReceivedToFrontend BackendModel
    | ProfileToFrontend MyProfile
    | MatchmakingToFrontend Bool
    | GameToFrontend FrontendOnlineGame
    | AccountResultToFrontend AccountOp (Maybe AccountError)
    | LeaderboardToFrontend Leaderboard
    | MyGamesToFrontend (List GameSummary)
    | ReplayToFrontend (Id GameId) (Maybe ReplayGame)
    | FriendsToFrontend FriendsList
    | PlayersFoundToFrontend String (List FriendRow)
    | PlayerToFrontend PlayerDetails
    | TournamentToFrontend TournamentView
    | ChallengeToFrontend ChallengeView
    | FeedbackSentToFrontend
    | AdminViewToFrontend AdminView
    | AdminShotToFrontend Int String



-- HELPERS


type alias Position =
    { x : Float
    , y : Float
    }


type alias Size =
    { width : Float
    , height : Float
    }
