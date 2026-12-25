module Evergreen.V65.Types exposing (..)

import Browser
import Effect.Browser.Navigation
import Effect.Http
import Effect.Lamdera
import Effect.Time
import Evergreen.V65.I18n
import Evergreen.V65.Id
import Evergreen.V65.LocalStorage
import Evergreen.V65.Rating
import Evergreen.V65.Tutorial.Types
import Random
import SeqDict
import Url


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
    | ReplayRoute (Evergreen.V65.Id.Id Evergreen.V65.Id.GameId)
    | FriendsRoute
    | TournamentRoute


type alias BlockedPlayer =
    { ref : String
    , name : String
    }


type alias CurvePoint =
    { at : Int
    , rating : Int
    }


type alias MyProfile =
    { name : String
    , rating : Evergreen.V65.Rating.Rating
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


type AccountMode
    = CreateAccountMode
    | LoginMode


type AccountError
    = NameTaken
    | BadName
    | BadPassword
    | WrongCredentials
    | Locked
    | Busy
    | AlreadySignedIn
    | NotSignedIn
    | AppleFailed
    | OtherApple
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


type alias LeaderboardRow =
    { rank : Int
    , name : String
    , rating : Evergreen.V65.Rating.Rating
    , games : Int
    , isMe : Bool
    , ref : String
    }


type alias Leaderboard =
    { top : List LeaderboardRow
    , me : Maybe LeaderboardRow
    }


type alias Position =
    { x : Float
    , y : Float
    }


type alias Size =
    { width : Float
    , height : Float
    }


type alias PlayerProfile =
    { name : String
    , rating : Evergreen.V65.Rating.Rating
    , games : Int
    , wins : Int
    , draws : Int
    , losses : Int
    , lastSeen : Effect.Time.Posix
    , xp : Int
    , xpDay : Int
    , curve : List CurvePoint
    }


type alias PasswordHash =
    { salt : String
    , hash : String
    }


type StoredPassword
    = Salted PasswordHash
    | LegacySha256 String
    | NoPassword


type alias Account =
    { profile : PlayerProfile
    , password : StoredPassword
    , legacyEmail : Maybe String
    , sessions : List Effect.Lamdera.SessionId
    }


type alias LoginFailure =
    { count : Int
    , lockedUntil : Effect.Time.Posix
    }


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


type PlayerKey
    = GuestKey Effect.Lamdera.SessionId
    | AccountKey String
    | BotKey String


type alias QueueEntry =
    { player : PlayerKey
    , session : Effect.Lamdera.SessionId
    , since : Effect.Time.Posix
    , botAt : Effect.Time.Posix
    }


type alias Seat =
    { player : PlayerKey
    , name : String
    , ratingBefore : Evergreen.V65.Rating.Rating
    , missedInARow : Int
    }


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


type GameResult
    = Won
    | Lost
    | Draw


type alias Move =
    { boardIndex : Int
    , cellIndex : Int
    }


type alias Play =
    { boards : List SmallBoard
    , currentPlayer : PlayerSide
    , winner : Maybe PlayerSide
    , gameResult : Maybe GameResult
    , activeBoard : Maybe Int
    , lastMove : Maybe Move
    }


type EndReason
    = ByBoard
    | ByForfeit
    | ByTimeout
    | ByAbort


type alias XpGain =
    { gained : Int
    , total : Int
    }


type alias BackendEnding =
    { winner : Maybe PlayerSide
    , reason : EndReason
    , xAfter : Evergreen.V65.Rating.Rating
    , oAfter : Evergreen.V65.Rating.Rating
    , at : Effect.Time.Posix
    , xXp : XpGain
    , oXp : XpGain
    }


type alias TournamentScore =
    { points : Int
    , doubled : Bool
    }


type alias TournamentGame =
    { number : Int
    , x : Maybe TournamentScore
    , o : Maybe TournamentScore
    }


type alias ServerGame =
    { id : Evergreen.V65.Id.Id Evergreen.V65.Id.GameId
    , x : Seat
    , o : Seat
    , play : Play
    , moveHistory : List Move
    , startedAt : Effect.Time.Posix
    , turnDeadline : Effect.Time.Posix
    , ending : Maybe BackendEnding
    , rated : Bool
    , tournament : Maybe TournamentGame
    }


type alias PushDevice =
    { token : String
    , env : String
    , language : Evergreen.V65.I18n.Language
    , addedAt : Effect.Time.Posix
    }


type alias Challenge =
    { from : PlayerKey
    , fromName : String
    , createdAt : Effect.Time.Posix
    , accepter : Maybe PlayerKey
    , to : Maybe PlayerKey
    }


type ReportReason
    = OffensiveName
    | Cheating
    | OtherReason


type alias Report =
    { from : PlayerKey
    , fromName : String
    , target : PlayerKey
    , name : String
    , reason : ReportReason
    , at : Effect.Time.Posix
    }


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


type alias RecordSeat =
    { player : PlayerKey
    , name : String
    , rating : Evergreen.V65.Rating.Rating
    , change : Int
    , listed : Bool
    }


type alias GameRecord =
    { id : Evergreen.V65.Id.Id Evergreen.V65.Id.GameId
    , endedAt : Effect.Time.Posix
    , x : RecordSeat
    , o : RecordSeat
    , rated : Bool
    , winner : Maybe PlayerSide
    , reason : EndReason
    , moves : String
    }


type alias TournamentRow =
    { points : Int
    , games : Int
    , wins : Int
    , streak : Int
    , since : Int
    , sheet : String
    }


type alias TournamentSearch =
    { player : PlayerKey
    , botAt : Int
    }


type alias TournamentTable =
    { number : Int
    , x : String
    , o : String
    , endsAt : Int
    }


type alias TournamentPlace =
    { place : Int
    , points : Int
    }


type alias TournamentPast =
    { number : Int
    , players : Int
    , podium :
        List
            { player : PlayerKey
            , place : Int
            , points : Int
            , games : Int
            }
    , people : SeqDict.SeqDict PlayerKey TournamentPlace
    }


type alias Medals =
    { gold : Int
    , silver : Int
    , bronze : Int
    }


type alias TournamentState =
    { number : Int
    , rows : SeqDict.SeqDict PlayerKey TournamentRow
    , called : Bool
    , searching : List TournamentSearch
    , regulars : SeqDict.SeqDict String Int
    , tables : List TournamentTable
    , previous : Maybe TournamentPast
    , medals : SeqDict.SeqDict PlayerKey Medals
    }


type alias BackendModel =
    { now : Effect.Time.Posix
    , seed : Random.Seed
    , guests : SeqDict.SeqDict Effect.Lamdera.SessionId PlayerProfile
    , accounts : SeqDict.SeqDict String Account
    , signedIn : SeqDict.SeqDict Effect.Lamdera.SessionId String
    , loginFailures : SeqDict.SeqDict String LoginFailure
    , bots : SeqDict.SeqDict String Bot
    , queue : List QueueEntry
    , games : SeqDict.SeqDict (Evergreen.V65.Id.Id Evergreen.V65.Id.GameId) ServerGame
    , finishedGames : SeqDict.SeqDict (Evergreen.V65.Id.Id Evergreen.V65.Id.GameId) ServerGame
    , connections : SeqDict.SeqDict Effect.Lamdera.SessionId (List Effect.Lamdera.ClientId)
    , pushDevices : SeqDict.SeqDict Effect.Lamdera.SessionId PushDevice
    , remindersSent : SeqDict.SeqDict PlayerKey Int
    , challenges : SeqDict.SeqDict String Challenge
    , blocks : SeqDict.SeqDict PlayerKey (List BlockedPlayer)
    , reports : List Report
    , feedbacks : List Feedback
    , nextFeedbackId : Int
    , trusted : List String
    , admins : List String
    , appleIds : SeqDict.SeqDict String String
    , history : List GameRecord
    , follows : SeqDict.SeqDict PlayerKey (List PlayerKey)
    , invitedAt : SeqDict.SeqDict PlayerKey Int
    , tournament : TournamentState
    }


type alias SeatView =
    { name : String
    , rating : Evergreen.V65.Rating.Rating
    , ref : String
    }


type alias GameEnding =
    { result : GameResult
    , reason : EndReason
    , ratingBefore : Evergreen.V65.Rating.Rating
    , ratingAfter : Evergreen.V65.Rating.Rating
    , xpGained : Int
    , xpTotal : Int
    }


type alias TournamentMark =
    { number : Int
    , score : Maybe TournamentScore
    }


type alias FrontendOnlineGame =
    { id : Evergreen.V65.Id.Id Evergreen.V65.Id.GameId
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
    , replayable : Bool
    , tournament : Maybe TournamentMark
    }


type OfflineOpponent
    = BotOpponent BotDifficulty
    | FriendOpponent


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


type FrontendGame
    = OnlineGame FrontendOnlineGame
    | OfflineGame FrontendOfflineGame


type PushPermission
    = PushPrompt
    | PushGranted
    | PushDenied


type alias NativeApp =
    { version : String
    , build : Int
    , channel : String
    }


type alias NativeInfo =
    { platform : String
    , push : PushPermission
    , notNow : Int
    , askedAt : Int
    , app : NativeApp
    , apple : Bool
    , gameCenter : Bool
    }


type ChallengeProblem
    = ChallengeExpired
    | ChallengeBusy
    | ChallengeDeclined


type ChallengeView
    = NoChallenge
    | MyChallenge String
    | JoiningChallenge String
    | WaitingFor String
    | ChallengeGone ChallengeProblem
    | InvitedPlayer String
    | InvitedBy String String


type PlayerCardStep
    = CardMain
    | CardReasons
    | CardReported


type alias Against =
    { wins : Int
    , draws : Int
    , losses : Int
    }


type alias PlayerDetails =
    { ref : String
    , rating : Evergreen.V65.Rating.Rating
    , games : Int
    , wins : Int
    , draws : Int
    , losses : Int
    , xp : Int
    , curve : List CurvePoint
    , against : Against
    }


type alias PlayerCard =
    { ref : String
    , name : String
    , rating : Evergreen.V65.Rating.Rating
    , step : PlayerCardStep
    , details : Maybe PlayerDetails
    }


type FeedbackStep
    = FeedbackWriting
    | FeedbackSending
    | FeedbackSent


type alias FeedbackForm =
    { text : String
    , shot : String
    , sketch : String
    , motion : String
    , step : FeedbackStep
    }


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


type alias TrustedPlayer =
    { id : String
    , name : String
    }


type alias AdminView =
    { accounts : Int
    , guests : Int
    , connected : Int
    , liveGames : Int
    , feedbacks : List FeedbackRow
    , trusted : List TrustedPlayer
    , notice : String
    }


type alias GameSummary =
    { id : Evergreen.V65.Id.Id Evergreen.V65.Id.GameId
    , opponent : String
    , result : GameResult
    , change : Maybe Int
    , endedAt : Effect.Time.Posix
    }


type alias ReplayGame =
    { id : Evergreen.V65.Id.Id Evergreen.V65.Id.GameId
    , me : SeatView
    , opponent : SeatView
    , selfSide : PlayerSide
    , result : GameResult
    , reason : EndReason
    , change : Maybe Int
    , moves : List Move
    }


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


type ReplayPage
    = ReplayLoading
    | ReplayMissing
    | ReplayOpen Replay


type Presence
    = PresenceOnline
    | PresencePlaying
    | PresenceAway


type alias FriendRow =
    { ref : String
    , name : String
    , rating : Evergreen.V65.Rating.Rating
    , presence : Presence
    , followed : Bool
    }


type alias FriendsList =
    { following : List FriendRow
    , followers : List FriendRow
    }


type alias TournamentLine =
    { place : Int
    , ref : String
    , name : String
    , rating : Evergreen.V65.Rating.Rating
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


type TournamentNotice
    = TournamentSoon
    | TournamentOver Int Int Int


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


type alias TournamentPage =
    { view : Maybe TournamentView
    , gap : Int
    , utcOffset : Int
    , nextAt : Maybe Int
    , notice :
        Maybe
            { what : TournamentNotice
            , until : Int
            }
    }


type alias FrontendModel =
    { key : Effect.Browser.Navigation.Key
    , route : Route
    , localStorage : Evergreen.V65.LocalStorage.LocalStorage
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
    , tutorialState : Maybe Evergreen.V65.Tutorial.Types.TutorialStep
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
    , adminShots : SeqDict.SeqDict Int String
    , myGames : Maybe (List GameSummary)
    , replay : ReplayPage
    , friends : Maybe FriendsList
    , friendSearch : String
    , playersFound : Maybe (List FriendRow)
    , tournament : TournamentPage
    }


type FirstPlayer
    = HumanBegins
    | BotBegins
    | RandomBegins


type ReplayStep
    = FirstPosition
    | PreviousMove
    | NextMove
    | LastPosition


type TournamentOp
    = TournamentInfo
    | TournamentJoin
    | TournamentPlay
    | TournamentStop


type AppleOp
    = AppleIn
    | AppleDelete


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


type FrontendMsg
    = UrlClicked Browser.UrlRequest
    | UrlChanged Url.Url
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
    | ChangeLanguage Evergreen.V65.I18n.Language
    | CloseDebugger
    | UndoMove
    | RedoMove
    | ToggleDarkMode
    | ToggleSound
    | ToggleDebugMode
    | ReceivedLocalStorage Evergreen.V65.LocalStorage.LocalStorage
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
    | OpenReplay (Evergreen.V65.Id.Id Evergreen.V65.Id.GameId)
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
    | OpenPlayerCard String String Evergreen.V65.Rating.Rating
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


type ToBackend
    = NoOpToBackend
    | HelloToBackend
    | RequestBackendModelToBackend
    | JoinMatchmakingToBackend
    | LeaveMatchmakingToBackend
    | MakeMoveToBackend (Evergreen.V65.Id.Id Evergreen.V65.Id.GameId) Move
    | AbandonGameToBackend (Evergreen.V65.Id.Id Evergreen.V65.Id.GameId)
    | RegisterToBackend String String
    | LoginToBackend String String
    | LogoutToBackend
    | DeleteAccountToBackend String
    | AppleToBackend AppleOp String
    | SetPasswordToBackend String
    | RenameToBackend String
    | RequestLeaderboardToBackend
    | RequestMyGamesToBackend
    | RequestReplayToBackend (Evergreen.V65.Id.Id Evergreen.V65.Id.GameId)
    | FriendsToBackend
    | SearchPlayersToBackend String
    | PlayerToBackend String
    | FollowToBackend String Bool
    | InviteToBackend String
    | DeclineInviteToBackend String
    | TournamentToBackend TournamentOp
    | RegisterPushToBackend String Evergreen.V65.I18n.Language
    | CreateChallengeToBackend
    | CancelChallengeToBackend
    | AcceptChallengeToBackend String
    | ReportPlayerToBackend String ReportReason
    | BlockPlayerToBackend String Bool
    | FeedbackToBackend
        { text : String
        , context : String
        , shot : String
        }
    | AdminViewToBackend
    | AdminTrustToBackend String Bool
    | AdminShotToBackend Int


type BackendMsg
    = NoOpBackendMsg
    | ClientConnected Effect.Lamdera.SessionId Effect.Lamdera.ClientId
    | ClientDisconnected Effect.Lamdera.SessionId Effect.Lamdera.ClientId
    | BackendTick Effect.Time.Posix
    | BotAcceptsDue String
    | BotMoveDue (Evergreen.V65.Id.Id Evergreen.V65.Id.GameId) Int
    | PushAnswered Effect.Lamdera.SessionId String (Maybe String)
    | FeedbackShotFetched Effect.Lamdera.ClientId Int (Result Effect.Http.Error String)
    | AppleChecked Effect.Lamdera.SessionId AppleOp (Result Effect.Http.Error String)


type AccountOp
    = OpRegister
    | OpLogin
    | OpLogout
    | OpDelete
    | OpRename
    | OpApple
    | OpSetPassword


type ToFrontend
    = NoOpToFrontend
    | BackendModelReceivedToFrontend BackendModel
    | ProfileToFrontend MyProfile
    | MatchmakingToFrontend Bool
    | GameToFrontend FrontendOnlineGame
    | AccountResultToFrontend AccountOp (Maybe AccountError)
    | LeaderboardToFrontend Leaderboard
    | MyGamesToFrontend (List GameSummary)
    | ReplayToFrontend (Evergreen.V65.Id.Id Evergreen.V65.Id.GameId) (Maybe ReplayGame)
    | FriendsToFrontend FriendsList
    | PlayersFoundToFrontend String (List FriendRow)
    | PlayerToFrontend PlayerDetails
    | TournamentToFrontend TournamentView
    | ChallengeToFrontend ChallengeView
    | FeedbackSentToFrontend
    | AdminViewToFrontend AdminView
    | AdminShotToFrontend Int String
