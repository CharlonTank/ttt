module Evergreen.V37.Types exposing (..)

import Browser
import Effect.Browser.Navigation
import Effect.Lamdera
import Effect.Time
import Evergreen.V37.I18n
import Evergreen.V37.Id
import Evergreen.V37.LocalStorage
import Evergreen.V37.Rating
import Evergreen.V37.Tutorial.Types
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


type alias MyProfile =
    { name : String
    , rating : Evergreen.V37.Rating.Rating
    , games : Int
    , wins : Int
    , draws : Int
    , losses : Int
    , signedIn : Bool
    , rank : Maybe Int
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
    , rating : Evergreen.V37.Rating.Rating
    , games : Int
    , isMe : Bool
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
    , rating : Evergreen.V37.Rating.Rating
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
    , ratingBefore : Evergreen.V37.Rating.Rating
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


type alias BackendEnding =
    { winner : Maybe PlayerSide
    , reason : EndReason
    , xAfter : Evergreen.V37.Rating.Rating
    , oAfter : Evergreen.V37.Rating.Rating
    , at : Effect.Time.Posix
    }


type alias ServerGame =
    { id : Evergreen.V37.Id.Id Evergreen.V37.Id.GameId
    , x : Seat
    , o : Seat
    , play : Play
    , moveHistory : List Move
    , startedAt : Effect.Time.Posix
    , turnDeadline : Effect.Time.Posix
    , ending : Maybe BackendEnding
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
    , games : SeqDict.SeqDict (Evergreen.V37.Id.Id Evergreen.V37.Id.GameId) ServerGame
    , finishedGames : SeqDict.SeqDict (Evergreen.V37.Id.Id Evergreen.V37.Id.GameId) ServerGame
    , connections : SeqDict.SeqDict Effect.Lamdera.SessionId (List Effect.Lamdera.ClientId)
    }


type alias SeatView =
    { name : String
    , rating : Evergreen.V37.Rating.Rating
    }


type alias GameEnding =
    { result : GameResult
    , reason : EndReason
    , ratingBefore : Evergreen.V37.Rating.Rating
    , ratingAfter : Evergreen.V37.Rating.Rating
    }


type alias FrontendOnlineGame =
    { id : Evergreen.V37.Id.Id Evergreen.V37.Id.GameId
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


type alias FrontendModel =
    { key : Effect.Browser.Navigation.Key
    , route : Route
    , localStorage : Evergreen.V37.LocalStorage.LocalStorage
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
    , tutorialState : Maybe Evergreen.V37.Tutorial.Types.TutorialStep
    , botDifficultyMenuOpen : Bool
    , inMatchmaking : Bool
    , isLoading : Bool
    , backendModel : Maybe BackendModel
    , frontendGame : Maybe FrontendGame
    }


type FirstPlayer
    = HumanBegins
    | BotBegins
    | RandomBegins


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
    | ChangeLanguage Evergreen.V37.I18n.Language
    | CloseDebugger
    | UndoMove
    | RedoMove
    | ToggleDarkMode
    | ToggleSound
    | ToggleDebugMode
    | ReceivedLocalStorage Evergreen.V37.LocalStorage.LocalStorage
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


type ToBackend
    = NoOpToBackend
    | HelloToBackend
    | RequestBackendModelToBackend
    | JoinMatchmakingToBackend
    | LeaveMatchmakingToBackend
    | MakeMoveToBackend (Evergreen.V37.Id.Id Evergreen.V37.Id.GameId) Move
    | AbandonGameToBackend (Evergreen.V37.Id.Id Evergreen.V37.Id.GameId)
    | RegisterToBackend String String
    | LoginToBackend String String
    | LogoutToBackend
    | DeleteAccountToBackend String
    | RenameToBackend String
    | RequestLeaderboardToBackend


type BackendMsg
    = NoOpBackendMsg
    | ClientConnected Effect.Lamdera.SessionId Effect.Lamdera.ClientId
    | ClientDisconnected Effect.Lamdera.SessionId Effect.Lamdera.ClientId
    | BackendTick Effect.Time.Posix
    | BotMoveDue (Evergreen.V37.Id.Id Evergreen.V37.Id.GameId) Int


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
