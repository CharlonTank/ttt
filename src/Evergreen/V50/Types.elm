module Evergreen.V50.Types exposing (..)

import Browser
import Effect.Browser.Navigation
import Effect.Http
import Effect.Lamdera
import Effect.Time
import Evergreen.V50.I18n
import Evergreen.V50.Id
import Evergreen.V50.LocalStorage
import Evergreen.V50.Rating
import Evergreen.V50.Tutorial.Types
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


type alias BlockedPlayer =
    { ref : String
    , name : String
    }


type alias MyProfile =
    { name : String
    , rating : Evergreen.V50.Rating.Rating
    , games : Int
    , wins : Int
    , draws : Int
    , losses : Int
    , signedIn : Bool
    , rank : Maybe Int
    , blocked : List BlockedPlayer
    , admin : Bool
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
    , rating : Evergreen.V50.Rating.Rating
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
    , rating : Evergreen.V50.Rating.Rating
    , games : Int
    , wins : Int
    , draws : Int
    , losses : Int
    , lastSeen : Effect.Time.Posix
    }


type alias PasswordHash =
    { salt : String
    , hash : String
    }


type StoredPassword
    = Salted PasswordHash
    | LegacySha256 String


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
    , ratingBefore : Evergreen.V50.Rating.Rating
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


type alias BackendEnding =
    { winner : Maybe PlayerSide
    , reason : EndReason
    , xAfter : Evergreen.V50.Rating.Rating
    , oAfter : Evergreen.V50.Rating.Rating
    , at : Effect.Time.Posix
    }


type alias ServerGame =
    { id : Evergreen.V50.Id.Id Evergreen.V50.Id.GameId
    , x : Seat
    , o : Seat
    , play : Play
    , moveHistory : List Move
    , startedAt : Effect.Time.Posix
    , turnDeadline : Effect.Time.Posix
    , ending : Maybe BackendEnding
    , rated : Bool
    }


type alias PushDevice =
    { token : String
    , env : String
    , language : Evergreen.V50.I18n.Language
    , addedAt : Effect.Time.Posix
    }


type alias Challenge =
    { from : PlayerKey
    , fromName : String
    , createdAt : Effect.Time.Posix
    , accepter : Maybe PlayerKey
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


type alias BackendModel =
    { now : Effect.Time.Posix
    , seed : Random.Seed
    , guests : SeqDict.SeqDict Effect.Lamdera.SessionId PlayerProfile
    , accounts : SeqDict.SeqDict String Account
    , signedIn : SeqDict.SeqDict Effect.Lamdera.SessionId String
    , loginFailures : SeqDict.SeqDict String LoginFailure
    , bots : SeqDict.SeqDict String Bot
    , queue : List QueueEntry
    , games : SeqDict.SeqDict (Evergreen.V50.Id.Id Evergreen.V50.Id.GameId) ServerGame
    , finishedGames : SeqDict.SeqDict (Evergreen.V50.Id.Id Evergreen.V50.Id.GameId) ServerGame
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
    }


type alias SeatView =
    { name : String
    , rating : Evergreen.V50.Rating.Rating
    , ref : String
    }


type alias GameEnding =
    { result : GameResult
    , reason : EndReason
    , ratingBefore : Evergreen.V50.Rating.Rating
    , ratingAfter : Evergreen.V50.Rating.Rating
    }


type alias FrontendOnlineGame =
    { id : Evergreen.V50.Id.Id Evergreen.V50.Id.GameId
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
    }


type ChallengeProblem
    = ChallengeExpired
    | ChallengeBusy


type ChallengeView
    = NoChallenge
    | MyChallenge String
    | JoiningChallenge String
    | WaitingFor String
    | ChallengeGone ChallengeProblem


type PlayerCardStep
    = CardMain
    | CardReasons
    | CardReported


type alias PlayerCard =
    { ref : String
    , name : String
    , rating : Evergreen.V50.Rating.Rating
    , step : PlayerCardStep
    }


type FeedbackStep
    = FeedbackWriting
    | FeedbackSending
    | FeedbackSent


type alias FeedbackForm =
    { text : String
    , shot : String
    , sketch : String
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


type alias FrontendModel =
    { key : Effect.Browser.Navigation.Key
    , route : Route
    , localStorage : Evergreen.V50.LocalStorage.LocalStorage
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
    , tutorialState : Maybe Evergreen.V50.Tutorial.Types.TutorialStep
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
    }


type FirstPlayer
    = HumanBegins
    | BotBegins
    | RandomBegins


type NativeEvent
    = NativeWeb
    | NativeStatus NativeInfo
    | NativePushToken String
    | NativePushOpened String
    | NativeCopied
    | NativeShake String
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
    | ChangeLanguage Evergreen.V50.I18n.Language
    | CloseDebugger
    | UndoMove
    | RedoMove
    | ToggleDarkMode
    | ToggleSound
    | ToggleDebugMode
    | ReceivedLocalStorage Evergreen.V50.LocalStorage.LocalStorage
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
    | OpenPlayerCard String String Evergreen.V50.Rating.Rating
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
    | MakeMoveToBackend (Evergreen.V50.Id.Id Evergreen.V50.Id.GameId) Move
    | AbandonGameToBackend (Evergreen.V50.Id.Id Evergreen.V50.Id.GameId)
    | RegisterToBackend String String
    | LoginToBackend String String
    | LogoutToBackend
    | DeleteAccountToBackend String
    | RenameToBackend String
    | RequestLeaderboardToBackend
    | RegisterPushToBackend String Evergreen.V50.I18n.Language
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
    | BotMoveDue (Evergreen.V50.Id.Id Evergreen.V50.Id.GameId) Int
    | PushAnswered Effect.Lamdera.SessionId String (Maybe String)
    | FeedbackShotFetched Effect.Lamdera.ClientId Int (Result Effect.Http.Error String)


type AccountOp
    = OpRegister
    | OpLogin
    | OpLogout
    | OpDelete
    | OpRename


type ToFrontend
    = NoOpToFrontend
    | BackendModelReceivedToFrontend BackendModel
    | ProfileToFrontend MyProfile
    | MatchmakingToFrontend Bool
    | GameToFrontend FrontendOnlineGame
    | AccountResultToFrontend AccountOp (Maybe AccountError)
    | LeaderboardToFrontend Leaderboard
    | ChallengeToFrontend ChallengeView
    | FeedbackSentToFrontend
    | AdminViewToFrontend AdminView
    | AdminShotToFrontend Int String
