module Frontend exposing (..)

import Achievements
import Admin exposing (view)
import AppVersions
import Audio exposing (Sound(..))
import Bot
import Browser exposing (UrlRequest(..))
import Color
import Curve
import Debugger
import Dict exposing (Dict)
import Duration
import Effect.Browser.Dom as Dom exposing (HtmlId)
import Effect.Browser.Events
import Effect.Browser.Navigation as Nav exposing (Key)
import Effect.Command as Command exposing (Command, FrontendOnly)
import Effect.Lamdera
import Effect.Process
import Effect.Subscription as Subscription exposing (Subscription)
import Effect.Task
import Effect.Time
import Friends.View
import GameLogic
    exposing
        ( checkBigBoardWinner
        , checkSmallBoardWinner
        , emptySmallBoard
        , getAllAvailableMoves
        , isBigBoardComplete
        , isSmallBoardComplete
        , isValidMove
        , makeMove
        )
import History
import History.View
import Html exposing (..)
import Html.Attributes exposing (..)
import Html.Events exposing (onClick, onInput)
import I18n exposing (Language(..), Translation, languageToString, stringToLanguage, tierName, translations)
import Id exposing (GameId, Id(..))
import Json.Decode as D
import Json.Encode as E
import Lamdera
import Levels
import Native
import Lamdera.Json as Json
import List.Extra as List
import LocalStorage exposing (LocalStorageUpdate(..), localStorageDecoder)
import Palette.Animation as Animation
import Palette.Button as Button
import Palette.Container as Container
import Palette.Layout as Layout
import Palette.Modal as Modal
import Palette.Typography as T
import Palette.Utils as Utils
import Random
import Random.Extra
import Rating exposing (Rating)
import SeqDict
import String
import SvgIcons
import Theme exposing (..)
import Tournament.View
import Tutorial.Tutorial exposing (getTutorialBoard, isTutorialMoveValid)
import Tutorial.Types exposing (TutorialStep(..))
import Tutorial.View exposing (viewTutorialCell)
import Types exposing (..)
import UUID
import Url


app =
    Effect.Lamdera.frontend
        Lamdera.sendToBackend
        app_


app_ =
    { init = init
    , onUrlRequest = UrlClicked
    , onUrlChange = UrlChanged
    , update = \msg model -> withDevice model (update msg model) |> Tournament.View.follow model
    , updateFromBackend = \msg model -> withDevice model (updateFromBackend msg model) |> Tournament.View.follow model
    , subscriptions = subscriptions
    , view = view
    }


{-| What the phone does around a game, whatever message changed it: the screen stays on while one is played, the
iPhone's Game Center gets what was earned, and a player who just won may be asked for a rating by the store.
-}
withDevice : FrontendModel -> ( FrontendModel, Command FrontendOnly ToBackend FrontendMsg ) -> ( FrontendModel, Command FrontendOnly ToBackend FrontendMsg )
withDevice before ( after, command ) =
    let
        justEnded =
            case ( endedGame before, endedGame after ) of
                ( Nothing, Just game ) ->
                    Just game

                _ ->
                    Nothing

        earned =
            (justEnded |> Maybe.map Achievements.fromGame |> Maybe.withDefault [])
                ++ (if after.me /= before.me then
                        after.me |> Maybe.map Achievements.fromProfile |> Maybe.withDefault []

                    else
                        []
                   )

        wonOnline =
            case justEnded of
                Just (OnlineGame game) ->
                    Maybe.map .result game.ending == Just Won

                _ ->
                    False
    in
    ( after
    , Command.batch
        [ command
        , if isPlaying before /= isPlaying after then
            Native.keepAwake (isPlaying after)

          else
            Command.none
        , if earned == [] then
            Command.none

          else
            Native.achievements earned
        , if wonOnline && Maybe.withDefault 0 (Maybe.map .games after.me) >= gamesBeforeReview then
            Native.askReview

          else
            Command.none
        ]
    )


{-| Tamalou's number (owner 22/11/2026: 50 games left almost nobody to ask).
-}
gamesBeforeReview : Int
gamesBeforeReview =
    8


{-| The game on the screen, once it is over.
-}
endedGame : FrontendModel -> Maybe FrontendGame
endedGame model =
    case ( model.route, model.frontendGame ) of
        ( GameRoute _, Just (OnlineGame game) ) ->
            if game.ending /= Nothing then
                model.frontendGame

            else
                Nothing

        ( GameRoute _, Just (OfflineGame game) ) ->
            if game.winner /= Nothing || game.gameResult /= Nothing || isBigBoardComplete game.boards then
                model.frontendGame

            else
                Nothing

        _ ->
            Nothing


isPlaying : FrontendModel -> Bool
isPlaying model =
    case ( model.route, model.frontendGame ) of
        ( GameRoute _, Just _ ) ->
            endedGame model == Nothing

        _ ->
            False


init : Url.Url -> Key -> ( FrontendModel, Command FrontendOnly ToBackend FrontendMsg )
init url key =
    let
        initModel : FrontendModel
        initModel =
            { key = key
            , route = route
            , localStorage = LocalStorage.default
            , seed = Nothing
            , me = Nothing
            , accountForm = emptyAccountForm
            , leaderboard = Nothing
            , now = Effect.Time.millisToPosix 0
            , rulesModalVisible = False
            , frClickCount = 0
            , debuggerVisible = False
            , debuggerPosition = { x = 0, y = 0 }
            , isDraggingDebugger = False
            , dragOffset = { x = 0, y = 0 }
            , debuggerSize = { width = 300, height = 200 }
            , isResizingDebugger = False
            , selectedDifficulty = Nothing
            , showAbandonConfirm = False
            , tutorialState = Nothing
            , botDifficultyMenuOpen = False
            , inMatchmaking = False
            , isLoading = True
            , backendModel = Nothing
            , frontendGame = Nothing
            , native = Nothing
            , pushPrompt = False
            , challenge =
                case challengeCode of
                    Just code ->
                        JoiningChallenge code

                    Nothing ->
                        NoChallenge
            , linkCopied = False
            , playerCard = Nothing
            , feedback = Nothing
            , updateDismissed = False
            , admin = Nothing
            , adminTrustInput = ""
            , adminShots = SeqDict.empty
            , myGames = Nothing
            , friends = Nothing
            , friendSearch = ""
            , playersFound = Nothing
            , tournament = Tournament.View.init
            , replay = ReplayLoading
            }

        route =
            routeFromUrl url

        challengeCode =
            challengeCodeFromUrl url
    in
    ( initModel
    , Command.batch
        [ LocalStorage.getLocalStorage
        , startLoadingAnimation
        , Effect.Lamdera.sendToBackend HelloToBackend
        , Native.requestStatus
        , case challengeCode of
            Just code ->
                Command.batch
                    [ Effect.Lamdera.sendToBackend (AcceptChallengeToBackend code)
                    , Nav.replaceUrl key "/"
                    ]

            Nothing ->
                Command.none
        , if route == AdminRoute then
            Effect.Lamdera.sendToBackend AdminViewToBackend

          else if route == LeaderboardRoute then
            Effect.Lamdera.sendToBackend RequestLeaderboardToBackend

          else
            requestGames route
        , Effect.Task.perform GotTime Effect.Time.now
        , Tournament.View.askUtcOffset
        ]
    )


routeFromUrl : Url.Url -> Route
routeFromUrl url =
    case url.path of
        "/admin" ->
            AdminRoute

        "/account" ->
            AccountRoute

        "/leaderboard" ->
            LeaderboardRoute

        "/friends" ->
            FriendsRoute

        "/tournament" ->
            TournamentRoute

        _ ->
            case String.split "/" url.path of
                [ "", "games" ] ->
                    MyGamesRoute

                [ "", "games", gameId ] ->
                    UUID.fromString gameId |> Result.map (Id >> ReplayRoute) |> Result.withDefault MyGamesRoute

                _ ->
                    HomeRoute


{-| A friend's challenge link: /d/CODE -}
challengeCodeFromUrl : Url.Url -> Maybe String
challengeCodeFromUrl url =
    case String.split "/" url.path of
        [ "", "d", code ] ->
            if String.length code >= 4 && String.length code <= 12 then
                Just code

            else
                Nothing

        _ ->
            Nothing


challengeLink : String -> String
challengeLink code =
    "https://morpion.lamdera.app/d/" ++ code


startLoadingAnimation : Command FrontendOnly ToBackend FrontendMsg
startLoadingAnimation =
    Effect.Process.sleep (Duration.milliseconds 1000)
        |> Effect.Task.perform (\_ -> LoadingComplete)


update : FrontendMsg -> FrontendModel -> ( FrontendModel, Command FrontendOnly ToBackend FrontendMsg )
update msg ({ localStorage } as model) =
    case msg of
        UrlClicked urlRequest ->
            case urlRequest of
                Browser.Internal url ->
                    ( model
                    , Nav.pushUrl model.key (Url.toString url)
                    )

                Browser.External url ->
                    ( model
                    , Nav.load url
                    )

        UrlChanged url ->
            let
                newRoute =
                    routeFromUrl url
            in
            case ( newRoute, model.route ) of
                ( HomeRoute, GameRoute _ ) ->
                    -- A game lives at "/" too: the URL only changes for the pages around it
                    ( model, Command.none )

                ( HomeRoute, ReplayRoute gameId ) ->
                    ( { model
                        | route =
                            if isGameJustEnded gameId model then
                                -- Back from its replay: its result window again
                                GameRoute OnlineGameMode

                            else
                                HomeRoute
                      }
                    , Command.none
                    )

                _ ->
                    ( { model | route = newRoute, replay = ReplayLoading }
                    , if newRoute == AdminRoute then
                        Effect.Lamdera.sendToBackend AdminViewToBackend

                      else if newRoute == LeaderboardRoute then
                        Effect.Lamdera.sendToBackend RequestLeaderboardToBackend

                      else
                        requestGames newRoute
                    )

        CellClicked move ->
            model.frontendGame
                |> Maybe.map
                    (\frontendGame ->
                        case frontendGame of
                            OnlineGame onlineGame ->
                                if onlineGame.currentMoveIndex < List.length onlineGame.moveHistory - 1 then
                                    ( model, Command.none )

                                else if onlineGame.currentPlayer /= onlineGame.selfSide || onlineGame.ending /= Nothing || not (isValidMove onlineGame move) then
                                    ( model, Audio.playSound ErrorSound )

                                else
                                    handlePlayerMove onlineGame model OnlineGameMode move
                                        |> (\( updatedFrontendGame, cmd ) ->
                                                ( { model | frontendGame = Just <| OnlineGame updatedFrontendGame }
                                                , Command.batch [ cmd, Effect.Lamdera.sendToBackend (MakeMoveToBackend onlineGame.id move) ]
                                                )
                                           )

                            OfflineGame offlineGame ->
                                if offlineGame.currentMoveIndex < List.length offlineGame.moveHistory - 1 then
                                    ( model, Command.none )

                                else
                                    case model.route of
                                        GameRoute (WithBot difficulty) ->
                                            handlePlayerMove offlineGame model (WithBot difficulty) move
                                                |> (\( updatedFrontendGame, cmd ) ->
                                                        let
                                                            -- Not after the player's winning move: the bot has nothing left to play
                                                            botIsPlaying =
                                                                updatedFrontendGame.gameResult == Nothing

                                                            a : FrontendOfflineGame
                                                            a =
                                                                { updatedFrontendGame | botIsPlaying = botIsPlaying }
                                                        in
                                                        ( { model | frontendGame = Just (OfflineGame a) }
                                                        , if botIsPlaying then
                                                            Command.batch
                                                                [ cmd
                                                                , Effect.Task.perform (always BotMove) (Effect.Process.sleep (Duration.milliseconds 100))
                                                                ]

                                                          else
                                                            cmd
                                                        )
                                                   )

                                        GameRoute WithFriend ->
                                            handlePlayerMove offlineGame model WithFriend move
                                                |> (\( updatedFrontendGame, cmd ) ->
                                                        ( { model | frontendGame = Just <| OfflineGame updatedFrontendGame }
                                                        , cmd
                                                        )
                                                   )

                                        _ ->
                                            ( model, Command.none )
                    )
                |> Maybe.withDefault ( model, Command.none )

        BotMove ->
            case ( model.route, model.frontendGame ) of
                ( GameRoute (WithBot difficulty), Just (OfflineGame game) ) ->
                    let
                        botMove =
                            Bot.findBestMove game difficulty

                        ( newFrontendGame, cmd ) =
                            case botMove of
                                Just move ->
                                    handlePlayerMove game model (WithBot difficulty) move

                                Nothing ->
                                    ( game, Command.none )
                    in
                    ( { model | frontendGame = Just (OfflineGame { newFrontendGame | botIsPlaying = False }) }, cmd )

                _ ->
                    ( model, Command.none )

        RestartGame ->
            ( { model
                | frontendGame = Nothing
              }
            , Command.none
            )

        StartGameWithFriend ->
            ( { model
                | route = GameRoute WithFriend
                , frontendGame = Just (OfflineGame (initialOfflineFrontendGame FriendOpponent False))
              }
            , Audio.playSound ButtonClickSound
            )

        StartGameWithBot ->
            ( { model | botDifficultyMenuOpen = True }
            , Audio.playSound ButtonClickSound
            )

        SelectBotDifficulty difficulty ->
            ( { model
                | selectedDifficulty = Just difficulty
              }
            , Audio.playSound ButtonClickSound
            )

        StartBotGame difficulty firstPlayer ->
            Just ()
                |> Maybe.map
                    (\() ->
                        let
                            ( botBegins, newSeed ) =
                                case firstPlayer of
                                    HumanBegins ->
                                        ( False, model.seed )

                                    BotBegins ->
                                        ( True, model.seed )

                                    RandomBegins ->
                                        Random.step Random.Extra.bool (model.seed |> Maybe.withDefault (Random.initialSeed 42))
                                            |> Tuple.mapSecond Just
                        in
                        ( { model
                            | route = GameRoute <| WithBot difficulty
                            , frontendGame = Just <| OfflineGame <| initialOfflineFrontendGame (BotOpponent difficulty) botBegins
                            , seed = newSeed
                          }
                        , Command.batch
                            [ Audio.playSound ButtonClickSound
                            , if botBegins then
                                Effect.Task.perform (always BotMove) (Effect.Process.sleep (Duration.milliseconds 100))

                              else
                                Command.none
                            ]
                        )
                    )
                |> Maybe.withDefault ( model, Command.none )

        GotTime time ->
            ( { model | seed = Just <| Random.initialSeed (Effect.Time.posixToMillis time), now = time }
            , Command.none
            )

        ReturnToMenu ->
            ( { model
                | route = HomeRoute
                , frontendGame = Nothing
                , tutorialState = Nothing
              }
            , Command.batch
                [ Audio.playSound ButtonClickSound
                , if model.route == AccountRoute || model.route == LeaderboardRoute || model.route == TournamentRoute then
                    Nav.pushUrl model.key "/"

                  else
                    Command.none
                ]
            )

        CancelBotDifficulty ->
            ( { model | botDifficultyMenuOpen = False }
            , Audio.playSound ButtonClickSound
            )

        PlayForMeAgainstTheBotClicked ->
            case ( model.route, model.frontendGame ) of
                ( GameRoute (WithBot _), Just (OfflineGame frontendGame) ) ->
                    ( { model | frontendGame = Just <| OfflineGame { frontendGame | botIsPlaying = True } }
                    , Command.batch
                        [ Effect.Task.perform (always PlayForMeAgainstTheBot) (Effect.Process.sleep (Duration.milliseconds 100))
                        , Audio.playSound (MoveSound frontendGame.currentPlayer)
                        ]
                    )

                _ ->
                    ( model, Command.none )

        PlayForMeAgainstTheBot ->
            case ( model.route, model.frontendGame ) of
                ( GameRoute (WithBot _), Just (OfflineGame frontendGame) ) ->
                    let
                        ( newModel, cmd ) =
                            case Bot.findBestMove frontendGame Elite of
                                Just move ->
                                    let
                                        ( newFrontendGame, moveCmd ) =
                                            handlePlayerMove frontendGame model (WithBot Elite) move

                                        botIsPlaying =
                                            newFrontendGame.gameResult == Nothing
                                    in
                                    ( { model | frontendGame = Just <| OfflineGame { newFrontendGame | botIsPlaying = botIsPlaying } }
                                    , if botIsPlaying then
                                        Command.batch
                                            [ moveCmd
                                            , Effect.Task.perform (always BotMove) (Effect.Process.sleep (Duration.milliseconds 100))
                                            ]

                                      else
                                        moveCmd
                                    )

                                Nothing ->
                                    ( model, Command.none )
                    in
                    ( newModel, cmd )

                _ ->
                    ( model, Command.none )

        ChangeLanguage lang ->
            let
                newLocalStorage =
                    { localStorage | language = lang }
            in
            ( { model
                | localStorage = newLocalStorage
                , frClickCount =
                    if lang == FR then
                        model.frClickCount + 1

                    else
                        model.frClickCount
              }
            , Command.batch
                [ LocalStorage.storeValue (LocalStorage.LanguageUpdate lang)
                , Audio.playSound ButtonClickSound
                ]
            )

        CloseDebugger ->
            ( { model | debuggerVisible = False, frClickCount = 0 }, Command.none )

        UndoMove ->
            model.frontendGame
                |> Maybe.map
                    (\f ->
                        case f of
                            OfflineGame offlineGame ->
                                OfflineGame <| handleUndoMove offlineGame

                            OnlineGame onlineGame ->
                                OnlineGame <| handleUndoMove onlineGame
                    )
                |> Maybe.map (\newFrontendGame -> ( { model | frontendGame = Just newFrontendGame }, Command.none ))
                |> Maybe.withDefault ( model, Command.none )

        RedoMove ->
            model.frontendGame
                |> Maybe.map
                    (\frontendGame ->
                        case frontendGame of
                            OfflineGame offlineGame ->
                                OfflineGame <| handleRedoMove offlineGame

                            OnlineGame onlineGame ->
                                OnlineGame <| handleRedoMove onlineGame
                    )
                |> Maybe.map (\newFrontendGame -> ( { model | frontendGame = Just newFrontendGame }, Command.none ))
                |> Maybe.withDefault ( model, Command.none )

        ToggleDarkMode ->
            let
                newPreference =
                    case localStorage.userPreference of
                        DarkMode ->
                            LightMode

                        LightMode ->
                            SystemMode

                        SystemMode ->
                            DarkMode
            in
            ( { model | localStorage = { localStorage | userPreference = newPreference } }
            , Command.batch
                [ LocalStorage.storeValue (LocalStorage.ThemePreferenceUpdate newPreference)
                , Audio.playSound ButtonClickSound
                ]
            )

        ToggleSound ->
            let
                newLocalStorage =
                    { localStorage | soundEnabled = not localStorage.soundEnabled }
            in
            ( { model | localStorage = newLocalStorage }
            , LocalStorage.storeValue (LocalStorage.SoundUpdate newLocalStorage.soundEnabled)
            )

        ToggleDebugMode ->
            ( model, Command.none )

        ReceivedLocalStorage localStorage_ ->
            ( { model | localStorage = localStorage_ }
            , Command.none
            )

        StartDraggingDebugger mouseX mouseY ->
            ( { model
                | isDraggingDebugger = True
                , dragOffset =
                    { x = mouseX - model.debuggerPosition.x
                    , y = mouseY - model.debuggerPosition.y
                    }
              }
            , Command.none
            )

        StopDraggingDebugger ->
            ( { model | isDraggingDebugger = False }, Command.none )

        DragDebugger mouseX mouseY ->
            if model.isDraggingDebugger then
                ( { model
                    | debuggerPosition =
                        { x = mouseX - model.dragOffset.x
                        , y = mouseY - model.dragOffset.y
                        }
                  }
                , Command.none
                )

            else
                ( model, Command.none )

        StartResizingDebugger ->
            ( { model | isResizingDebugger = True }, Command.none )

        StopResizingDebugger ->
            ( { model | isResizingDebugger = False }, Command.none )

        ResizeDebugger mouseX mouseY ->
            if model.isResizingDebugger then
                let
                    newWidth =
                        mouseX - model.debuggerPosition.x

                    newHeight =
                        mouseY - model.debuggerPosition.y

                    constrainedWidth =
                        Basics.max 200 newWidth

                    constrainedHeight =
                        Basics.max 150 newHeight
                in
                ( { model
                    | debuggerSize =
                        { width = constrainedWidth
                        , height = constrainedHeight
                        }
                  }
                , Command.none
                )

            else
                ( model, Command.none )

        NoOp ->
            ( model, Command.none )

        ToggleRulesModal ->
            ( { model | rulesModalVisible = not model.rulesModalVisible }
            , Audio.playSound ButtonClickSound
            )

        StartOnlineGame ->
            let
                -- "Play again" from a finished online game goes back home while searching
                leavingFinishedGame =
                    case model.frontendGame of
                        Just (OnlineGame game) ->
                            game.ending /= Nothing

                        _ ->
                            False
            in
            ( { model
                | inMatchmaking = True
                , route =
                    if leavingFinishedGame then
                        HomeRoute

                    else
                        model.route
                , frontendGame =
                    if leavingFinishedGame then
                        Nothing

                    else
                        model.frontendGame
              }
            , Command.batch
                [ Effect.Lamdera.sendToBackend JoinMatchmakingToBackend
                , Audio.playSound ButtonClickSound
                ]
            )

        LeaveMatchmaking ->
            ( { model | inMatchmaking = False }
            , Effect.Lamdera.sendToBackend LeaveMatchmakingToBackend
            )

        Tick newTime ->
            ( { model | now = newTime }
            , -- Who is there changes while one looks
              if model.route == FriendsRoute && modBy 10 (Effect.Time.posixToMillis newTime // 1000) == 0 then
                Effect.Lamdera.sendToBackend FriendsToBackend

              else
                Command.none
            )

        ShowAbandonConfirm ->
            ( { model | showAbandonConfirm = True }, Command.none )

        HideAbandonConfirm ->
            ( { model | showAbandonConfirm = False }, Command.none )

        ConfirmAbandon frontendGame ->
            case frontendGame of
                OnlineGame onlineGame ->
                    -- The ending (and the rating change) comes back from the server
                    ( { model | showAbandonConfirm = False }
                    , Effect.Lamdera.sendToBackend (AbandonGameToBackend onlineGame.id)
                    )

                OfflineGame offlineGame ->
                    ( { model
                        | showAbandonConfirm = False
                        , frontendGame = Just <| OfflineGame { offlineGame | gameResult = Just Lost }
                      }
                    , Command.batch
                        [ Audio.playSound LoseSound
                        ]
                    )

        StartTutorial ->
            ( { model
                | tutorialState = Just TutorialStep1
                , frontendGame = Just <| OfflineGame <| getTutorialBoard TutorialStep1
                , route = TutorialRoute
                , rulesModalVisible = False
              }
            , Audio.playSound ButtonClickSound
            )

        NextTutorialStep ->
            Maybe.map
                (\tutorialState ->
                    let
                        ( nextStep, soundCommand ) =
                            case tutorialState of
                                TutorialStep1 ->
                                    ( Just TutorialStep2, Audio.playSound (MoveSound X) )

                                TutorialStep2 ->
                                    ( Just TutorialStep3, Audio.playSound ButtonClickSound )

                                TutorialStep3 ->
                                    ( Just TutorialStep4, Command.batch [ Audio.playSound (MoveSound X), Audio.playSound SmallWinSound ] )

                                TutorialStep4 ->
                                    ( Just TutorialStep5, Audio.playSound ButtonClickSound )

                                TutorialStep5 ->
                                    ( Just TutorialStep6, Command.batch [ Audio.playSound (MoveSound X), Audio.playSound WinSound ] )

                                TutorialStep6 ->
                                    ( Nothing, Audio.playSound ButtonClickSound )
                    in
                    ( { model
                        | tutorialState = nextStep
                        , frontendGame = Maybe.map (getTutorialBoard >> OfflineGame) nextStep
                      }
                    , soundCommand
                    )
                )
                model.tutorialState
                |> Maybe.withDefault ( model, Command.none )

        CompleteTutorial ->
            ( { model
                | tutorialState = Nothing
                , route = HomeRoute
                , frontendGame = Nothing
              }
            , Audio.playSound ButtonClickSound
            )

        LoadingComplete ->
            ( { model | isLoading = False }, Command.none )

        KeyLeft ->
            case model.route of
                ReplayRoute _ ->
                    update (ReplayGoTo PreviousMove) model

                _ ->
                    update UndoMove model

        KeyRight ->
            case model.route of
                ReplayRoute _ ->
                    update (ReplayGoTo NextMove) model

                _ ->
                    update RedoMove model

        NavigateToFriends ->
            ( { model | route = FriendsRoute, friendSearch = "", playersFound = Nothing }
            , Command.batch [ Nav.pushUrl model.key "/friends", Audio.playSound ButtonClickSound ]
            )

        NavigateToTournament ->
            Tournament.View.navigate model

        TournamentAsked op ->
            Tournament.View.asked op model

        GotUtcOffset minutes ->
            ( { model | tournament = model.tournament |> (\page -> { page | utcOffset = minutes }) }, Command.none )

        DismissTournamentNotice ->
            ( { model | tournament = model.tournament |> (\page -> { page | notice = Nothing }) }, Command.none )

        UpdateFriendSearch search ->
            ( { model
                | friendSearch = search
                , playersFound =
                    if String.length (String.trim search) >= 2 then
                        -- Those that still match stay until the answer: never a row that no longer fits what is typed
                        Maybe.andThen (Friends.View.stillMatching search) model.playersFound

                    else
                        Nothing
              }
            , if String.length (String.trim search) >= 2 then
                Effect.Lamdera.sendToBackend (SearchPlayersToBackend search)

              else
                Command.none
            )

        FollowPlayer ref on ->
            -- My lists come back from the server; the search shows it at once
            ( { model
                | playersFound =
                    Maybe.map
                        (List.map
                            (\row ->
                                if row.ref == ref then
                                    { row | followed = on }

                                else
                                    row
                            )
                        )
                        model.playersFound
              }
            , Command.batch [ Effect.Lamdera.sendToBackend (FollowToBackend ref on), Audio.playSound ButtonClickSound ]
            )

        InvitePlayer ref ->
            ( { model | playerCard = Nothing }
            , Command.batch [ Effect.Lamdera.sendToBackend (InviteToBackend ref), Audio.playSound ButtonClickSound ]
            )

        AcceptInvite code ->
            ( { model | challenge = JoiningChallenge code }
            , Command.batch [ Effect.Lamdera.sendToBackend (AcceptChallengeToBackend code), Audio.playSound ButtonClickSound ]
            )

        DeclineInvite code ->
            ( { model | challenge = NoChallenge }, Effect.Lamdera.sendToBackend (DeclineInviteToBackend code) )

        NavigateToMyGames ->
            -- UrlChanged asks the server for them
            ( { model | route = MyGamesRoute, myGames = Nothing }
            , Command.batch [ Nav.pushUrl model.key "/games", Audio.playSound ButtonClickSound ]
            )

        OpenReplay ((Id uuid) as gameId) ->
            ( { model | route = ReplayRoute gameId, replay = ReplayLoading }
            , Command.batch [ Nav.pushUrl model.key ("/games/" ++ UUID.toString uuid), Audio.playSound ButtonClickSound ]
            )

        LeaveReplay ->
            let
                ( route, url ) =
                    case model.route of
                        ReplayRoute gameId ->
                            if isGameJustEnded gameId model then
                                ( GameRoute OnlineGameMode, "/" )

                            else
                                ( MyGamesRoute, "/games" )

                        _ ->
                            ( MyGamesRoute, "/games" )
            in
            ( { model | route = route }
            , Command.batch [ Nav.pushUrl model.key url, Audio.playSound ButtonClickSound ]
            )

        ReplayGoTo step ->
            ( updateReplay (History.step step) model, Command.none )

        ReplayPlayPause ->
            ( updateReplay History.playPause model, Command.none )

        ReplayTick _ ->
            ( updateReplay History.tick model, Command.none )

        NavigateToAccount ->
            ( { model | route = AccountRoute, accountForm = emptyAccountForm }
            , Command.batch [ Nav.pushUrl model.key "/account", Audio.playSound ButtonClickSound ]
            )

        NavigateToLeaderboard ->
            ( { model | route = LeaderboardRoute }
            , Command.batch
                [ Nav.pushUrl model.key "/leaderboard"
                , Effect.Lamdera.sendToBackend RequestLeaderboardToBackend
                , Audio.playSound ButtonClickSound
                ]
            )

        TogglePasswordVisibility ->
            updateAccountForm (\form -> { form | passwordVisible = not form.passwordVisible }) model

        SetAccountMode mode ->
            updateAccountForm (\form -> { form | mode = mode, error = Nothing }) model

        UpdateAccountName name ->
            updateAccountForm (\form -> { form | name = name, error = Nothing }) model

        UpdateAccountPassword password ->
            updateAccountForm (\form -> { form | password = password, error = Nothing }) model

        AccountSubmitted ->
            let
                form =
                    model.accountForm
            in
            ( { model | accountForm = { form | waiting = True, error = Nothing } }
            , Effect.Lamdera.sendToBackend
                (case form.mode of
                    CreateAccountMode ->
                        RegisterToBackend form.name form.password

                    LoginMode ->
                        LoginToBackend form.name form.password
                )
            )

        LogOut ->
            updateAccountForm (\form -> { form | waiting = True, error = Nothing }) model
                |> Tuple.mapSecond (\_ -> Effect.Lamdera.sendToBackend LogoutToBackend)

        AskDeleteAccount ask ->
            updateAccountForm (\form -> { form | confirmDelete = ask, password = "", error = Nothing }) model

        DeleteAccountSubmitted ->
            updateAccountForm (\form -> { form | waiting = True, error = Nothing }) model
                |> Tuple.mapSecond (\_ -> Effect.Lamdera.sendToBackend (DeleteAccountToBackend model.accountForm.password))

        ShowAchievements ->
            ( model, Command.batch [ Audio.playSound ButtonClickSound, Native.showAchievements ] )

        SignInWithApple op ->
            updateAccountForm (\form -> { form | waiting = True, error = Nothing }) model
                |> Tuple.mapSecond (\_ -> Native.appleSignIn op)

        SetPasswordSubmitted ->
            updateAccountForm (\form -> { form | waiting = True, error = Nothing }) model
                |> Tuple.mapSecond (\_ -> Effect.Lamdera.sendToBackend (SetPasswordToBackend model.accountForm.password))

        StartRename ->
            updateAccountForm (\form -> { form | renaming = Just (Maybe.map .name model.me |> Maybe.withDefault ""), error = Nothing }) model

        UpdateRename name ->
            updateAccountForm (\form -> { form | renaming = Just name, error = Nothing }) model

        RenameSubmitted ->
            case model.accountForm.renaming of
                Just name ->
                    updateAccountForm (\form -> { form | waiting = True, error = Nothing }) model
                        |> Tuple.mapSecond (\_ -> Effect.Lamdera.sendToBackend (RenameToBackend name))

                Nothing ->
                    ( model, Command.none )

        CreateChallenge ->
            let
                -- From the end of a friendly game ("New challenge"): back to the home screen, where it shows
                leavingFinishedGame =
                    case model.frontendGame of
                        Just (OnlineGame game) ->
                            game.ending /= Nothing

                        _ ->
                            False
            in
            ( { model
                | challenge = MyChallenge ""
                , linkCopied = False
                , route =
                    if leavingFinishedGame then
                        HomeRoute

                    else
                        model.route
                , frontendGame =
                    if leavingFinishedGame then
                        Nothing

                    else
                        model.frontendGame
              }
            , Command.batch
                [ Effect.Lamdera.sendToBackend CreateChallengeToBackend
                , if leavingFinishedGame then
                    Nav.pushUrl model.key "/"

                  else
                    Command.none
                ]
            )

        ShareChallenge code ->
            ( model
            , Native.share
                { title = "Ultimate Morpion"
                , text = model.localStorage.language |> translations |> .challengeShareText
                , url = challengeLink code
                }
            )

        CancelChallenge ->
            ( { model | challenge = NoChallenge }, Effect.Lamdera.sendToBackend CancelChallengeToBackend )

        DismissChallenge ->
            ( { model | challenge = NoChallenge }, Command.none )

        OpenPlayerCard ref name rating ->
            if String.isEmpty ref then
                ( model, Command.none )

            else
                ( { model | playerCard = Just { ref = ref, name = name, rating = rating, step = CardMain, details = Nothing } }
                , Effect.Lamdera.sendToBackend (PlayerToBackend ref)
                )

        ClosePlayerCard ->
            ( { model | playerCard = Nothing }, Command.none )

        OpenFeedback shot ->
            openFeedback shot model

        UpdateFeedbackText text ->
            ( { model | feedback = Maybe.map (\form -> { form | text = text }) model.feedback }, Command.none )

        UpdateFeedbackSketch sketch ->
            ( { model | feedback = Maybe.map (\form -> { form | sketch = sketch }) model.feedback }, Command.none )

        SendFeedback ->
            case model.feedback of
                Just form ->
                    if form.step == FeedbackWriting && (String.trim form.text /= "" || form.shot /= "") then
                        ( { model | feedback = Just { form | step = FeedbackSending } }
                        , Effect.Lamdera.sendToBackend
                            (FeedbackToBackend
                                { text = form.text
                                , context = feedbackContext model
                                , shot =
                                    if form.sketch /= "" then
                                        form.sketch

                                    else
                                        form.shot
                                }
                            )
                        )

                    else
                        ( model, Command.none )

                Nothing ->
                    ( model, Command.none )

        CloseFeedback ->
            ( { model | feedback = Nothing }, Command.none )

        DismissUpdate ->
            ( { model | updateDismissed = True }, Command.none )

        UpdateAdminTrustInput value ->
            ( { model | adminTrustInput = value }, Command.none )

        AdminTrust who on ->
            ( model, Effect.Lamdera.sendToBackend (AdminTrustToBackend who on) )

        AdminShowShot id ->
            ( model, Effect.Lamdera.sendToBackend (AdminShotToBackend id) )

        AdminRefresh ->
            ( model, Effect.Lamdera.sendToBackend AdminViewToBackend )

        ShowReportReasons ->
            ( { model | playerCard = model.playerCard |> Maybe.map (\card -> { card | step = CardReasons }) }, Command.none )

        ReportPlayer reason ->
            case model.playerCard of
                Just card ->
                    ( { model | playerCard = Just { card | step = CardReported } }
                    , Effect.Lamdera.sendToBackend (ReportPlayerToBackend card.ref reason)
                    )

                Nothing ->
                    ( model, Command.none )

        BlockPlayer on ->
            case model.playerCard of
                Just card ->
                    ( setBlocked card.ref card.name on model
                    , Effect.Lamdera.sendToBackend (BlockPlayerToBackend card.ref on)
                    )

                Nothing ->
                    ( model, Command.none )

        UnblockPlayer ref ->
            ( setBlocked ref "" False model, Effect.Lamdera.sendToBackend (BlockPlayerToBackend ref False) )

        NativeEventReceived event ->
            case event of
                NativeStatus info ->
                    ( { model | native = Just info }, Command.none )

                NativePushToken token ->
                    ( model, Effect.Lamdera.sendToBackend (RegisterPushToBackend token model.localStorage.language) )

                NativePushOpened "tournament" ->
                    if isPlaying model then
                        ( model, Command.none )

                    else
                        Tournament.View.navigate model

                NativeCopied ->
                    ( { model | linkCopied = True }, Command.none )

                NativeShake shot ->
                    openFeedback shot model

                NativeDiag motion ->
                    ( { model | feedback = Maybe.map (\form -> { form | motion = motion }) model.feedback }, Command.none )

                NativeApple op token ->
                    ( model, Effect.Lamdera.sendToBackend (AppleToBackend op token) )

                NativeAppleFailed _ error ->
                    -- A sheet the player closed says nothing (as in Tamalou)
                    updateAccountForm
                        (\form ->
                            { form
                                | waiting = False
                                , error =
                                    if error == "canceled" then
                                        Nothing

                                    else
                                        Just AppleFailed
                            }
                        )
                        model

                _ ->
                    ( model, Command.none )

        PushPromptAnswered yes ->
            ( { model | pushPrompt = False }
            , if yes then
                Native.askPermission

              else
                Native.notNow
            )

        CancelRename ->
            updateAccountForm (\form -> { form | renaming = Nothing, error = Nothing }) model


{-| The pages of "My games" ask the server for what they show, each time they open. -}
requestGames : Route -> Command FrontendOnly ToBackend FrontendMsg
requestGames route =
    case route of
        MyGamesRoute ->
            Effect.Lamdera.sendToBackend RequestMyGamesToBackend

        ReplayRoute gameId ->
            Effect.Lamdera.sendToBackend (RequestReplayToBackend gameId)

        FriendsRoute ->
            Effect.Lamdera.sendToBackend FriendsToBackend

        TournamentRoute ->
            Effect.Lamdera.sendToBackend (TournamentToBackend TournamentInfo)

        _ ->
            Command.none


updateReplay : (Replay -> Replay) -> FrontendModel -> FrontendModel
updateReplay change model =
    case model.replay of
        ReplayOpen replay ->
            { model | replay = ReplayOpen (change replay) }

        _ ->
            model


{-| The replay was opened from the result window, still there behind it. -}
isGameJustEnded : Id GameId -> FrontendModel -> Bool
isGameJustEnded gameId model =
    case model.frontendGame of
        Just (OnlineGame game) ->
            game.id == gameId && game.ending /= Nothing

        _ ->
            False


emptyAccountForm : AccountForm
emptyAccountForm =
    { mode = CreateAccountMode
    , name = ""
    , password = ""
    , passwordVisible = False
    , waiting = False
    , error = Nothing
    , confirmDelete = False
    , renaming = Nothing
    }


updateAccountForm : (AccountForm -> AccountForm) -> FrontendModel -> ( FrontendModel, Command FrontendOnly ToBackend FrontendMsg )
updateAccountForm change model =
    ( { model | accountForm = change model.accountForm }, Command.none )


handleUndoMove : FrontendGameState a -> FrontendGameState a
handleUndoMove frontendGame =
    if frontendGame.currentMoveIndex >= 0 then
        reconstructBoardFromMoves frontendGame.moveHistory (frontendGame.currentMoveIndex - 1) frontendGame

    else
        frontendGame


handleRedoMove : FrontendGameState a -> FrontendGameState a
handleRedoMove frontendGame =
    if frontendGame.currentMoveIndex < List.length frontendGame.moveHistory - 1 then
        reconstructBoardFromMoves frontendGame.moveHistory (frontendGame.currentMoveIndex + 1) frontendGame

    else
        frontendGame



-- { opponent : OfflineOpponent
-- , boards : List SmallBoard
-- , currentPlayer : PlayerSide
-- , self : Player
-- , selfSide : PlayerSide
-- , activeBoard : Maybe Int
-- , lastMove : Maybe Move
-- , moveHistory : List Move
-- , currentMoveIndex : Int
-- , winner : Maybe PlayerSide
-- , gameResult : Maybe GameResult
-- , botIsPlaying : Bool
-- }


initialOfflineFrontendGame : OfflineOpponent -> Bool -> FrontendOfflineGame
initialOfflineFrontendGame opponent botIsPlaying =
    { boards = List.repeat 9 emptySmallBoard
    , currentPlayer = X
    , selfSide =
        if botIsPlaying then
            O

        else
            X
    , activeBoard = Nothing
    , winner = Nothing
    , lastMove = Nothing
    , moveHistory = []
    , currentMoveIndex = -1
    , gameResult = Nothing
    , botIsPlaying = botIsPlaying
    , opponent = opponent
    }


updateFromBackend : ToFrontend -> FrontendModel -> ( FrontendModel, Command FrontendOnly ToBackend FrontendMsg )
updateFromBackend msg model =
    case msg of
        NoOpToFrontend ->
            ( model, Command.none )

        BackendModelReceivedToFrontend backendModel ->
            ( { model | backendModel = Just backendModel }, Command.none )

        ProfileToFrontend profile ->
            ( { model | me = Just profile }
            , if profile.admin && model.route == AdminRoute && model.admin == Nothing then
                Effect.Lamdera.sendToBackend AdminViewToBackend

              else
                Command.none
            )

        FeedbackSentToFrontend ->
            ( { model | feedback = Maybe.map (\form -> { form | step = FeedbackSent }) model.feedback }, Command.none )

        AdminViewToFrontend adminView ->
            ( { model
                | admin = Just adminView
                , adminTrustInput =
                    if String.endsWith "✓" adminView.notice then
                        ""

                    else
                        model.adminTrustInput
              }
            , Command.none
            )

        AdminShotToFrontend id picture ->
            ( { model | adminShots = SeqDict.insert id picture model.adminShots }, Command.none )

        MatchmakingToFrontend queued ->
            ( { model | inMatchmaking = queued }, Command.none )

        GameToFrontend incoming ->
            let
                -- The turn deadline in this device's clock, whatever its offset to the server
                game =
                    { incoming
                        | turnDeadline =
                            Effect.Time.millisToPosix
                                (Effect.Time.posixToMillis model.now
                                    + Effect.Time.posixToMillis incoming.turnDeadline
                                    - Effect.Time.posixToMillis incoming.serverNow
                                )
                    }

                previous =
                    case model.frontendGame of
                        Just (OnlineGame current) ->
                            if current.id == game.id then
                                Just current

                            else
                                Nothing

                        _ ->
                            Nothing

                isNew =
                    previous == Nothing

                justEnded =
                    game.ending /= Nothing && Maybe.andThen .ending previous == Nothing

                opponentMoved =
                    case previous of
                        Just current ->
                            List.length game.moveHistory > List.length current.moveHistory && game.currentPlayer == game.selfSide

                        Nothing ->
                            False

                -- Show a new game only if the player is not busy elsewhere (an old finished game left open stays)
                sound =
                    if justEnded && not isNew then
                        case Maybe.map .result game.ending of
                            Just Won ->
                                Audio.playSound WinSound

                            Just Lost ->
                                Audio.playSound LoseSound

                            _ ->
                                Audio.playSound DrawSound

                    else if isNew && game.ending == Nothing then
                        Audio.playSound PlayOnlineSound

                    else if opponentMoved then
                        case game.lastMove |> Maybe.andThen (\m -> List.getAt m.boardIndex game.boards) |> Maybe.andThen .winner of
                            Just _ ->
                                Audio.playSound SmallWinSound

                            Nothing ->
                                Audio.playSound (MoveSound (GameLogic.nextPlayer game.selfSide))

                    else
                        Command.none

                -- In the iPhone app: a light tap when the opponent played, a stronger one at the end
                haptic =
                    if justEnded && not isNew then
                        Native.haptic "HEAVY"

                    else if isNew && game.ending == Nothing then
                        Native.haptic "MEDIUM"

                    else if opponentMoved then
                        Native.haptic "LIGHT"

                    else
                        Command.none
            in
            if isNew && game.ending /= Nothing && model.route /= GameRoute OnlineGameMode then
                -- A finished game the player already left: don't pull them back into it
                ( model, Command.none )

            else if Maybe.andThen .ending previous /= Nothing then
                -- Every reconnection sends the last finished game again: this screen already has its ending
                ( model, Command.none )

            else
                ( { model
                    | frontendGame = Just (OnlineGame game)
                    , route = GameRoute OnlineGameMode
                    , inMatchmaking = False
                    , showAbandonConfirm = model.showAbandonConfirm && game.ending == Nothing

                    -- A game just ended: back on the home screen, the app may offer notifications (shouldOfferPush)
                    , pushPrompt = model.pushPrompt || justEnded
                    , challenge =
                        if isNew then
                            NoChallenge

                        else
                            model.challenge
                  }
                , Command.batch
                    [ sound
                    , haptic
                    , if model.route /= GameRoute OnlineGameMode then
                        Nav.pushUrl model.key "/"

                      else
                        Command.none
                    ]
                )

        ChallengeToFrontend challenge ->
            ( { model | challenge = challenge }, Command.none )

        AccountResultToFrontend op maybeError ->
            let
                form =
                    model.accountForm
            in
            case maybeError of
                Just error ->
                    ( { model | accountForm = { form | waiting = False, error = Just error } }, Audio.playSound ErrorSound )

                Nothing ->
                    case op of
                        OpRename ->
                            ( { model | accountForm = { form | waiting = False, renaming = Nothing } }, Command.none )

                        OpLogout ->
                            -- Logged out to sign in to another account, most of the time
                            -- (owner 17/12/2026, from the account the Apple sheet made by mistake)
                            ( { model | accountForm = { emptyAccountForm | mode = LoginMode } }, Command.none )

                        _ ->
                            -- Signed in, out, or deleted: the profile has come with it
                            ( { model | accountForm = emptyAccountForm }, Command.none )

        LeaderboardToFrontend board ->
            ( { model | leaderboard = Just board }, Command.none )

        FriendsToFrontend list ->
            ( { model | friends = Just list }, Command.none )

        TournamentToFrontend view_ ->
            ( Tournament.View.received view_ model, Command.none )

        PlayersFoundToFrontend search rows ->
            if search == model.friendSearch then
                ( { model | playersFound = Just rows }, Command.none )

            else
                ( model, Command.none )

        PlayerToFrontend details ->
            ( { model
                | playerCard =
                    Maybe.map
                        (\card ->
                            if card.ref == details.ref then
                                { card | details = Just details, rating = details.rating }

                            else
                                card
                        )
                        model.playerCard
              }
            , Command.none
            )

        MyGamesToFrontend games ->
            ( { model | myGames = Just games }, Command.none )

        ReplayToFrontend gameId maybeGame ->
            if model.route == ReplayRoute gameId then
                ( { model
                    | replay =
                        case maybeGame of
                            Just game ->
                                ReplayOpen (History.open game)

                            Nothing ->
                                ReplayMissing
                  }
                , Command.none
                )

            else
                ( model, Command.none )


isValidMove : FrontendGameState a -> Move -> Bool
isValidMove frontendGame move =
    frontendGame.boards
        |> List.getAt move.boardIndex
        |> Maybe.map
            (\sb ->
                GameLogic.isSmallBoardActive frontendGame.activeBoard move.boardIndex sb
                    && (case List.getAt move.cellIndex sb.cells of
                            Just cell ->
                                cell == Empty

                            Nothing ->
                                False
                       )
            )
        |> Maybe.withDefault False


handlePlayerMove : FrontendGameState a -> FrontendModel -> GameMode -> Move -> ( FrontendGameState a, Command FrontendOnly ToBackend FrontendMsg )
handlePlayerMove frontendGame model gameMode move =
    let
        newFrontendGame : FrontendGameState a
        newFrontendGame =
            makeMove frontendGame move frontendGame.currentPlayer

        newGameResult : Maybe GameResult
        newGameResult =
            case model.route of
                GameRoute (WithBot _) ->
                    case newFrontendGame.winner of
                        Just winner ->
                            if frontendGame.selfSide == winner then
                                Just Won

                            else
                                Just Lost

                        Nothing ->
                            if isBigBoardComplete newFrontendGame.boards then
                                Just Draw

                            else
                                Nothing

                GameRoute OnlineGameMode ->
                    case newFrontendGame.winner of
                        Just winner ->
                            if frontendGame.selfSide == winner then
                                Just Won

                            else
                                Just Lost

                        Nothing ->
                            if isBigBoardComplete newFrontendGame.boards then
                                Just Draw

                            else
                                Nothing

                _ ->
                    Nothing

        updatedFrontendGame =
            { newFrontendGame
                | gameResult = newGameResult
                , currentMoveIndex = List.length newFrontendGame.moveHistory
                , moveHistory = newFrontendGame.moveHistory ++ [ move ]
            }

        soundCommand =
            case newGameResult of
                Just Won ->
                    Audio.playSound WinSound

                Just Lost ->
                    Audio.playSound LoseSound

                Just Draw ->
                    Audio.playSound DrawSound

                Nothing ->
                    case
                        List.getAt move.boardIndex newFrontendGame.boards
                            |> Maybe.andThen .winner
                    of
                        Just _ ->
                            Audio.playSound SmallWinSound

                        Nothing ->
                            Audio.playSound (MoveSound frontendGame.currentPlayer)
    in
    if isValidMove frontendGame move then
        case gameMode of
            WithBot _ ->
                ( updatedFrontendGame
                , soundCommand
                )

            OnlineGameMode ->
                ( updatedFrontendGame, soundCommand )

            WithFriend ->
                ( updatedFrontendGame, soundCommand )

    else
        ( frontendGame, Audio.playSound ErrorSound )


view : FrontendModel -> Browser.Document FrontendMsg
view model =
    let
        ({ c, t } as userConfig) =
            { t = translations model.localStorage.language
            , c = themes model.localStorage.userPreference model.localStorage.systemMode
            }
    in
    { title = t.welcome
    , body =
        [ Html.node "style"
            []
            [ text """
                        /* Press Start 2P (SIL OFL, public/fonts/OFL.txt), served by the site itself and not by Google
                           Fonts: the shake's screenshot (modern-screenshot) can only embed a font from a style sheet
                           it may read, and without it iOS drew the picture in a script font (Charles, 15/12/2026) */
                        @font-face {
                            font-family: 'Press Start 2P';
                            font-style: normal;
                            font-weight: 400;
                            font-display: swap;
                            src: url(/fonts/press-start-2p-latin-ext.woff2) format('woff2');
                            unicode-range: U+0100-02BA, U+02BD-02C5, U+02C7-02CC, U+02CE-02D7, U+02DD-02FF, U+0304, U+0308, U+0329, U+1D00-1DBF, U+1E00-1E9F, U+1EF2-1EFF, U+2020, U+20A0-20AB, U+20AD-20C4, U+2113, U+2C60-2C7F, U+A720-A7FF;
                        }
                        @font-face {
                            font-family: 'Press Start 2P';
                            font-style: normal;
                            font-weight: 400;
                            font-display: swap;
                            src: url(/fonts/press-start-2p-latin.woff2) format('woff2');
                            unicode-range: U+0000-00FF, U+0131, U+0152-0153, U+02BB-02BC, U+02C6, U+02DA, U+02DC, U+0304, U+0308, U+0329, U+2000-206F, U+20AC, U+2122, U+2191, U+2193, U+2212, U+2215, U+FEFF, U+FFFD;
                        }
                        body {
                            font-family: 'Press Start 2P', monospace;
                        }
                        .game-symbol {
                            font-family: Arial, sans-serif;
                        }
                        @keyframes thinking {
                            0%, 100% { opacity: 0.3; transform: scale(0.8); }
                            50% { opacity: 1; transform: scale(1.2); }
                        }
                        @keyframes blink {
                            0% { opacity: 0.5; }
                            50% { opacity: 1; }
                            100% { opacity: 0.5; }
                        }
                        @keyframes bigBoardBlink {
                            0% { opacity: 0.8; }
                            50% { opacity: 1; }
                            100% { opacity: 0.8; }
                        }
                        @keyframes slideIn {
                            0% { transform: translateY(-20px); opacity: 0; }
                            100% { transform: translateY(0); opacity: 1; }
                        }
                        @keyframes pulse {
                            0% { transform: scale(1); }
                            50% { transform: scale(1.05); }
                            100% { transform: scale(1); }
                        }
                    """
            ]
        , div
            [ style "position" "relative"
            , style "min-height" "100vh"
            , style "width" "100%"
            , style "background" c.gradientBackground
            ]
            [ div
                [ style "min-height" "100vh"
                , style "background" c.gradientBackground
                , style "min-height" "100dvh"
                , style "width" "100%"
                , style "display" "flex"
                , style "align-items" "center"
                , style "justify-content" "center"
                , style "padding" "env(safe-area-inset-top, 10px) env(safe-area-inset-right, 10px) env(safe-area-inset-bottom, 10px) env(safe-area-inset-left, 10px)"
                , style "box-sizing" "border-box"
                , style "position" "absolute"
                , style "top" "0"
                , style "left" "0"
                , style "letter-spacing" "1px"
                , style "line-height" "1.5"
                , style "opacity"
                    (if model.isLoading then
                        "0"

                     else
                        "1"
                    )
                , style "transition" "opacity 0.3s ease-in"
                ]
                ([ viewLanguageSelector userConfig model
                 , viewSoundButton userConfig model
                 , case ( model.route, model.frontendGame, model.tutorialState ) of
                    ( HomeRoute, _, _ ) ->
                        viewHome userConfig model

                    ( TutorialRoute, Just (OfflineGame frontendGame), Just tutorialState ) ->
                        Tutorial.View.viewGame userConfig frontendGame tutorialState

                    -- ( GameRoute OnlineGameMode, Just (OnlineGame frontendGame), _ ) ->
                    --     viewGame userConfig model frontendGame OnlineGameMode
                    ( GameRoute mode, Just frontendGame, _ ) ->
                        viewGame userConfig model frontendGame mode

                    ( AdminRoute, _, _ ) ->
                        Admin.view userConfig model

                    ( AccountRoute, _, _ ) ->
                        viewAccount userConfig model

                    ( LeaderboardRoute, _, _ ) ->
                        viewLeaderboard userConfig model

                    ( MyGamesRoute, _, _ ) ->
                        History.View.myGames userConfig model

                    ( FriendsRoute, _, _ ) ->
                        Friends.View.friends userConfig model

                    ( TournamentRoute, _, _ ) ->
                        Tournament.View.page userConfig model

                    ( ReplayRoute _, _, _ ) ->
                        History.View.replay userConfig
                            (\replay -> viewBigBoard userConfig (History.frozen replay) False)
                            model.replay

                    _ ->
                        text "SHOULD NOT HAPPEN"
                 ]
                    ++ Debugger.view userConfig model
                    ++ [ case model.frontendGame of
                            Just (OnlineGame onlineGame) ->
                                if model.route == GameRoute OnlineGameMode then
                                    onlineGame.ending |> Maybe.map (viewOnlineResultModal userConfig model onlineGame) |> Maybe.withDefault (text "")

                                else
                                    -- Its replay is open: the window waits behind it
                                    text ""

                            Just (OfflineGame offlineGame) ->
                                case offlineGame.opponent of
                                    FriendOpponent ->
                                        viewFriendResultModal userConfig offlineGame

                                    BotOpponent _ ->
                                        offlineGame.gameResult |> Maybe.map (viewGameResultModal userConfig) |> Maybe.withDefault (text "")

                            Nothing ->
                                text ""
                       , if model.rulesModalVisible then
                            viewRulesModal userConfig model

                         else
                            text ""
                       , case model.playerCard of
                            Just card ->
                                viewPlayerCard userConfig model card

                            Nothing ->
                                text ""
                       , if model.route /= HomeRoute && isInvitation model.challenge then
                            viewChallenge userConfig model

                         else
                            text ""
                       , Tournament.View.notice userConfig model
                       , viewUpdatePopup userConfig model
                       , case model.feedback of
                            Just form ->
                                viewFeedback userConfig form

                            Nothing ->
                                text ""
                       , case model.tutorialState of
                            Just tutorialState ->
                                Tutorial.View.viewTutorialOverlay userConfig tutorialState

                            _ ->
                                text ""
                       ]
                )
            , if model.isLoading then
                viewLoadingScreen userConfig model

              else
                text ""
            ]
        ]
    }


viewGameButton : UserConfig -> HtmlId -> String -> FrontendMsg -> Html FrontendMsg
viewGameButton userConfig htmlId label msg =
    button
        (Button.secondary userConfig
            ++ [ style "margin" "10px 0"
               , style "width" "100%"
               , style "max-width" "300px"
               , style "line-height" "1.4"
               , onClick msg
               , Dom.idToAttribute htmlId
               ]
        )
        [ text label ]


playOnlineButton : UserConfig -> FrontendModel -> Html FrontendMsg
playOnlineButton ({ t } as userConfig) model =
    div
        Layout.flexColumnCenter
        [ button
            (Button.primary userConfig
                ++ Button.withShadow
                ++ (if model.inMatchmaking then
                        Button.disabled

                    else
                        []
                   )
                ++ [ style "margin" "10px"
                   , style "width" "100%"
                   , style "max-width" "300px"
                   , style "font-size" "1.2em"
                   , style "padding" "15px"
                   , onClick
                        (if model.inMatchmaking then
                            LeaveMatchmaking

                         else
                            StartOnlineGame
                        )
                   , Dom.idToAttribute <|
                        Dom.id
                            (if model.inMatchmaking then
                                "leave-matchmaking-button"

                             else
                                "start-online-game-button"
                            )
                   ]
            )
            [ if model.inMatchmaking then
                div
                    Layout.flexCenterWithGap
                    [ text t.searching
                    , viewThinkingIndicator
                    ]

              else
                div
                    Layout.flexCenterWithGap
                    [ SvgIcons.play "white"
                    , text t.playOnline
                    ]
            ]
        ]


viewHome : UserConfig -> FrontendModel -> Html FrontendMsg
viewHome ({ t, c } as userConfig) model =
    let
        halfButton htmlId label msg =
            button
                (Button.secondary userConfig
                    ++ [ style "flex" "1 1 auto"
                       , style "padding-left" "10px"
                       , style "padding-right" "10px"
                       , style "white-space" "nowrap"
                       , style "letter-spacing" "0"

                       -- « Leaderboard » and « Friends (12) » side by side, on 300 px and on the narrowest phones
                       , style "font-size" "clamp(9px, 3.1vw, 12px)"
                       , onClick msg
                       , Dom.idToAttribute htmlId
                       ]
                )
                [ text label ]
    in
    div
        (Container.card c
            ++ [ style "text-align" "center"
               , style "max-width" "440px"
               , style "width" "92%"
               , style "box-sizing" "border-box"
               , style "padding" "30px 14px"
               , style "color" c.text
               , style "margin" "64px 0 16px"
               ]
        )
        [ if model.botDifficultyMenuOpen then
            viewBotDifficultyMenu userConfig model

          else
            div []
                [ viewProfileChip userConfig model
                , T.h1 c t.welcome
                , T.text c t.description
                , playOnlineButton userConfig model
                , Tournament.View.homeButton userConfig model
                , viewGameButton userConfig (Dom.id "gameWithBot") t.playWithBot StartGameWithBot
                , div [ style "display" "flex", style "gap" "10px", style "width" "300px", style "max-width" "100%", style "margin" "10px auto" ]
                    [ halfButton (Dom.id "leaderboard") t.leaderboardTitle NavigateToLeaderboard
                    , halfButton (Dom.id "friends")
                        (case Friends.View.onlineCount model of
                            0 ->
                                t.friends

                            n ->
                                t.friends ++ " (" ++ String.fromInt n ++ ")"
                        )
                        NavigateToFriends
                    ]
                , viewGameButton userConfig (Dom.id "toggleRules") t.rulesTitle ToggleRulesModal
                , viewGameButton userConfig (Dom.id "challenge-friend") t.challengeFriend CreateChallenge
                , viewGameButton userConfig (Dom.id "gameWithFriend") t.playWithFriend StartGameWithFriend
                ]
        , if model.rulesModalVisible then
            viewRulesModal userConfig model

          else if model.challenge /= NoChallenge then
            viewChallenge userConfig model

          else if model.pushPrompt && shouldOfferPush model && model.route == HomeRoute && not model.inMatchmaking then
            viewPushPrompt userConfig

          else
            text ""
        ]


{-| In the iPhone app, after a game, once the player has played 3 games: never
when iOS already knows the answer, at most every 14 days, and never again after
3 "Not now" (Tamalou's rule).
-}
shouldOfferPush : FrontendModel -> Bool
shouldOfferPush model =
    case ( model.native, model.me ) of
        ( Just info, Just me ) ->
            (info.push == PushPrompt)
                && (me.games >= 3)
                && (info.notNow < 3)
                && (Effect.Time.posixToMillis model.now - info.askedAt >= 14 * 24 * 3600 * 1000)

        _ ->
            False


{-| What shows on any page, not only at home: an invitation, mine or another player's, and its answer.
-}
isInvitation : ChallengeView -> Bool
isInvitation challenge =
    case challenge of
        InvitedPlayer _ ->
            True

        InvitedBy _ _ ->
            True

        JoiningChallenge _ ->
            True

        ChallengeGone _ ->
            True

        _ ->
            False


viewChallenge : UserConfig -> FrontendModel -> Html FrontendMsg
viewChallenge ({ t, c } as userConfig) model =
    let
        card content =
            div Modal.overlay
                [ div (Modal.container c ++ [ Dom.idToAttribute (Dom.id "challenge") ]) content ]

        closeButton msg label idName =
            button (Button.secondary userConfig ++ [ onClick msg, Dom.idToAttribute (Dom.id idName) ]) [ text label ]
    in
    case model.challenge of
        MyChallenge "" ->
            card [ T.h2 c t.challengeTitle, T.text c t.challengeJoining ]

        MyChallenge code ->
            card
                [ T.h2 c t.challengeTitle
                , T.text c t.challengeExplain
                , div
                    [ style "margin" "14px 0"
                    , style "padding" "10px"
                    , style "border-radius" "10px"
                    , style "border" ("2px dashed " ++ c.border)
                    , style "font-size" "0.7em"
                    , style "word-break" "break-all"
                    , style "user-select" "all"
                    , Dom.idToAttribute (Dom.id "challenge-link")
                    ]
                    [ text (challengeLink code) ]
                , div [ style "display" "flex", style "flex-direction" "column", style "gap" "10px" ]
                    [ button
                        (Button.primary userConfig ++ [ onClick (ShareChallenge code), Dom.idToAttribute (Dom.id "challenge-share") ])
                        [ text
                            (if model.linkCopied then
                                t.challengeCopied

                             else
                                t.challengeShare
                            )
                        ]
                    , closeButton CancelChallenge t.cancelAbandon "challenge-cancel"
                    ]
                ]

        JoiningChallenge _ ->
            card [ T.h2 c t.challengeFriend, T.text c t.challengeJoining ]

        WaitingFor name ->
            card
                [ T.h2 c name
                , T.text c t.challengeWaiting
                , closeButton DismissChallenge t.cancelAbandon "challenge-dismiss"
                ]

        InvitedPlayer name ->
            card
                [ T.h2 c t.invitedTitle
                , div [ style "margin" "0 0 12px", Dom.idToAttribute (Dom.id "invited-player") ] [ text name ]
                , T.text c t.invitedWait
                , closeButton CancelChallenge t.cancelAbandon "invite-cancel"
                ]

        InvitedBy code name ->
            card
                [ T.h2 c name
                , T.text c t.invitesYou
                , div [ style "display" "flex", style "flex-direction" "column", style "gap" "10px" ]
                    [ button (Button.primary userConfig ++ [ onClick (AcceptInvite code), Dom.idToAttribute (Dom.id "invite-accept") ]) [ text t.acceptInvite ]
                    , closeButton (DeclineInvite code) t.declineInvite "invite-decline"
                    ]
                ]

        ChallengeGone problem ->
            card
                [ T.h2 c t.challengeFriend
                , T.text c
                    (case problem of
                        ChallengeExpired ->
                            t.challengeExpired

                        ChallengeBusy ->
                            t.challengeBusy

                        ChallengeDeclined ->
                            t.inviteDeclined
                    )
                , closeButton DismissChallenge t.close "challenge-dismiss"
                ]

        NoChallenge ->
            text ""


viewPushPrompt : UserConfig -> Html FrontendMsg
viewPushPrompt ({ t, c } as userConfig) =
    div
        Modal.overlay
        [ div
            (Modal.container c ++ [ Dom.idToAttribute (Dom.id "push-prompt") ])
            [ div [ style "font-size" "2.4em" ] [ text "🔔" ]
            , T.h2 c t.pushPromptTitle
            , T.text c t.pushPromptBody
            , div
                Layout.flexCenterWithGap
                [ button
                    (Button.primary userConfig
                        ++ [ onClick (PushPromptAnswered True), Dom.idToAttribute (Dom.id "push-yes") ]
                    )
                    [ text t.pushPromptYes ]
                , button
                    (Button.secondary userConfig
                        ++ [ onClick (PushPromptAnswered False), Dom.idToAttribute (Dom.id "push-later") ]
                    )
                    [ text t.pushPromptLater ]
                ]
            ]
        ]


viewGame : UserConfig -> FrontendModel -> FrontendGame -> GameMode -> Html FrontendMsg
viewGame ({ t, c } as userConfig) model frontendGame mode =
    let
        gameTitle =
            case mode of
                WithFriend ->
                    t.playingWithFriend

                WithBot difficulty ->
                    t.playingWithBot
                        (case difficulty of
                            Easy ->
                                t.easy

                            Medium ->
                                t.medium

                            Hard ->
                                t.hard

                            Elite ->
                                t.elite
                        )

                OnlineGameMode ->
                    t.playingOnline

        isBotPlaying =
            case frontendGame of
                OnlineGame _ ->
                    False

                OfflineGame onlineGame ->
                    onlineGame.botIsPlaying

        ( currentMoveIndex, moveHistory ) =
            case frontendGame of
                OnlineGame onlineGame ->
                    ( onlineGame.currentMoveIndex, onlineGame.moveHistory )

                OfflineGame offlineGame ->
                    ( offlineGame.currentMoveIndex, offlineGame.moveHistory )
    in
    div
        [ style "display" "flex"
        , style "flex-direction" "column"
        , style "padding-top" "56px"
        , style "padding-bottom" "10px"
        , style "border-radius" "20px"
        , style "box-shadow" "0 10px 30px rgba(0, 0, 0, 0.1)"
        , style "width" "100%"
        , style "max-width" "100vh"
        , style "margin" "auto"
        , style "box-sizing" "border-box"
        , style "position" "relative"
        , style "height" "100%"
        , style "background-color" c.background
        , style "color" c.text
        ]
        [ div
            [ style "text-align" "center"
            , style "padding" "10px"
            , style "flex-shrink" "0"
            ]
            [ case frontendGame of
                OnlineGame _ ->
                    text ""

                OfflineGame _ ->
                    text gameTitle
            , case frontendGame of
                OnlineGame onlineGame ->
                    viewStatusOnline userConfig model onlineGame

                OfflineGame offlineGame ->
                    viewStatusOffline userConfig offlineGame mode
            ]
        , div
            [ style "flex" "1"
            , style "display" "flex"
            , style "align-items" "center"
            , style "justify-content" "center"
            , style "min-height" "0"
            , style "padding" "10px"
            , style "position" "relative"
            ]
            [ div
                [ style "width" "min(100%, calc(100vh - 300px))"
                , style "aspect-ratio" "1/1"
                ]
                [ case frontendGame of
                    OnlineGame onlineGame ->
                        viewBigBoard userConfig onlineGame isBotPlaying

                    OfflineGame offlineGame ->
                        viewBigBoard userConfig (bothSidesPlayHere offlineGame) isBotPlaying
                ]
            ]
        , div
            [ style "padding" "10px"
            , style "flex-shrink" "0"
            ]
            [ case ( mode, frontendGame, endedGame model == Nothing ) of
                ( WithBot _, OfflineGame offlineGame, True ) ->
                    let
                        canIPlay =
                            offlineGame.winner == Nothing && not isBotPlaying && offlineGame.currentPlayer == offlineGame.selfSide
                    in
                    div []
                        [ button
                            [ style "padding" "12px"
                            , style "font-size" "0.8em"
                            , style "font-family" "inherit"
                            , style "background-color"
                                (if canIPlay then
                                    Color.primary

                                 else
                                    Color.disabled
                                )
                            , style "color" "white"
                            , style "border" "none"
                            , style "border-radius" "10px"
                            , style "cursor"
                                (if canIPlay then
                                    "pointer"

                                 else
                                    "not-allowed"
                                )
                            , style "transition" "all 0.2s ease"
                            , style "margin-bottom" "10px"
                            , style "width" "100%"
                            , onClick
                                (if canIPlay then
                                    PlayForMeAgainstTheBotClicked

                                 else
                                    NoOp
                                )
                            ]
                            [ text t.playForMe ]
                        , if model.showAbandonConfirm then
                            div
                                [ style "display" "flex"
                                , style "gap" "10px"
                                , style "margin-bottom" "10px"
                                ]
                                [ button
                                    [ style "flex" "1"
                                    , style "padding" "12px"
                                    , style "font-size" "0.8em"
                                    , style "font-family" "inherit"
                                    , style "background-color" Color.danger
                                    , style "color" "white"
                                    , style "border" "none"
                                    , style "border-radius" "10px"
                                    , style "cursor" "pointer"
                                    , style "transition" "all 0.2s ease"
                                    , onClick (ConfirmAbandon frontendGame)
                                    , Dom.idToAttribute (Dom.id "forfeit-confirm")
                                    ]
                                    [ text t.confirmAbandon ]
                                , button
                                    [ style "flex" "1"
                                    , style "padding" "12px"
                                    , style "font-size" "0.8em"
                                    , style "font-family" "inherit"
                                    , style "background-color" Color.primary
                                    , style "color" "white"
                                    , style "border" "none"
                                    , style "border-radius" "10px"
                                    , style "cursor" "pointer"
                                    , style "transition" "all 0.2s ease"
                                    , onClick HideAbandonConfirm
                                    ]
                                    [ text t.cancelAbandon ]
                                ]

                          else
                            button
                                [ style "padding" "12px"
                                , style "font-size" "0.8em"
                                , style "font-family" "inherit"
                                , style "background-color" Color.danger
                                , style "color" "white"
                                , style "border" "none"
                                , style "border-radius" "10px"
                                , style "cursor" "pointer"
                                , style "transition" "all 0.2s ease"
                                , style "margin-bottom" "10px"
                                , style "width" "100%"
                                , onClick ShowAbandonConfirm
                                , Dom.idToAttribute (Dom.id "forfeit-button")
                                ]
                                [ text t.abandon ]
                        ]

                ( OnlineGameMode, OnlineGame onlineGame, True ) ->
                    if model.showAbandonConfirm then
                        div
                            [ style "display" "flex"
                            , style "gap" "10px"
                            , style "margin-bottom" "10px"
                            ]
                            [ button
                                [ style "flex" "1"
                                , style "padding" "12px"
                                , style "font-size" "0.8em"
                                , style "font-family" "inherit"
                                , style "background-color" Color.danger
                                , style "color" "white"
                                , style "border" "none"
                                , style "border-radius" "10px"
                                , style "cursor" "pointer"
                                , style "transition" "all 0.2s ease"
                                , onClick (ConfirmAbandon frontendGame)
                                , Dom.idToAttribute (Dom.id "forfeit-confirm")
                                ]
                                [ text t.confirmAbandon ]
                            , button
                                [ style "flex" "1"
                                , style "padding" "12px"
                                , style "font-size" "0.8em"
                                , style "font-family" "inherit"
                                , style "background-color" Color.primary
                                , style "color" "white"
                                , style "border" "none"
                                , style "border-radius" "10px"
                                , style "cursor" "pointer"
                                , style "transition" "all 0.2s ease"
                                , onClick HideAbandonConfirm
                                ]
                                [ text t.cancelAbandon ]
                            ]

                    else
                        button
                            [ style "padding" "12px"
                            , style "font-size" "0.8em"
                            , style "font-family" "inherit"
                            , style "background-color" Color.danger
                            , style "color" "white"
                            , style "border" "none"
                            , style "border-radius" "10px"
                            , style "cursor" "pointer"
                            , style "transition" "all 0.2s ease"
                            , style "margin-bottom" "10px"
                            , style "width" "100%"
                            , onClick ShowAbandonConfirm
                            , Dom.idToAttribute (Dom.id "forfeit-button")
                            ]
                            [ text t.abandon ]

                _ ->
                    if model.tutorialState == Nothing then
                        button
                            [ style "padding" "12px"
                            , style "font-size" "0.8em"
                            , style "font-family" "inherit"
                            , style "background-color" Color.danger
                            , style "color" "white"
                            , style "border" "none"
                            , style "border-radius" "10px"
                            , style "cursor" "pointer"
                            , style "transition" "all 0.2s ease"
                            , style "margin-bottom" "10px"
                            , style "width" "100%"
                            , onClick ReturnToMenu
                            , Dom.idToAttribute
                                (Dom.id
                                    -- once the game is over, its window has the button of that name
                                    (if endedGame model == Nothing then
                                        "back-to-menu-button"

                                     else
                                        "leave-ended-game"
                                    )
                                )
                            ]
                            [ text t.backToMenu ]

                    else
                        text ""
            , div
                [ style "display" "flex"
                , style "gap" "10px"
                ]
                [ button
                    [ style "flex" "1"
                    , style "padding" "8px"
                    , style "font-size" "1.2em"
                    , style "background-color"
                        (if currentMoveIndex >= 0 then
                            Color.primary

                         else
                            Color.disabled
                        )
                    , style "color" "white"
                    , style "border" "none"
                    , style "border-radius" "6px"
                    , style "cursor"
                        (if currentMoveIndex >= 0 then
                            "pointer"

                         else
                            "not-allowed"
                        )
                    , style "display" "flex"
                    , style "align-items" "center"
                    , style "justify-content" "center"
                    , onClick UndoMove
                    , Dom.idToAttribute (Dom.id "undo-button")
                    ]
                    [ text "↩" ]
                , button
                    [ style "flex" "1"
                    , style "padding" "8px"
                    , style "font-size" "1.2em"
                    , style "background-color"
                        (if currentMoveIndex < List.length moveHistory - 1 then
                            Color.primary

                         else
                            Color.disabled
                        )
                    , style "color" "white"
                    , style "border" "none"
                    , style "border-radius" "6px"
                    , style "cursor"
                        (if currentMoveIndex < List.length moveHistory - 1 then
                            "pointer"

                         else
                            "not-allowed"
                        )
                    , style "display" "flex"
                    , style "align-items" "center"
                    , style "justify-content" "center"
                    , onClick RedoMove
                    , Dom.idToAttribute (Dom.id "redo-button")
                    ]
                    [ text "↪" ]
                ]
            ]
        ]


viewBotDifficultyMenu : UserConfig -> FrontendModel -> Html FrontendMsg
viewBotDifficultyMenu ({ t, c } as userConfig) model =
    div
        [ style "display" "flex"
        , style "flex-direction" "column"
        , style "gap" "10px"
        , style "width" "100%"
        ]
        [ h2
            [ style "margin" "0 0 15px 0"
            , style "color" c.text
            , style "font-size" "1.5em"
            ]
            [ text t.chooseDifficulty ]
        , viewDifficultyButton userConfig model t.easy Easy
        , viewDifficultyButton userConfig model t.medium Medium
        , viewDifficultyButton userConfig model t.hard Hard
        , viewDifficultyButton userConfig model t.elite Elite
        , case model.selectedDifficulty of
            Just difficulty ->
                div
                    [ style "display" "flex"
                    , style "gap" "10px"
                    , style "margin-top" "10px"
                    ]
                    [ button
                        [ style "flex" "1 1 0"
                        , style "min-width" "0"
                        , style "padding" "8px 4px"
                        , style "font-size" "clamp(10px, 3.2vw, 0.9em)"
                        , style "letter-spacing" "0"
                        , style "line-height" "1.4"
                        , style "background-color" Color.primary
                        , style "color" "white"
                        , style "border" "none"
                        , style "border-radius" "6px"
                        , style "cursor" "pointer"
                        , style "font-family" "inherit"
                        , onClick (StartBotGame difficulty HumanBegins)
                        , Dom.idToAttribute (Dom.id "human-starts-button")
                        ]
                        [ text t.humanStarts ]
                    , button
                        [ style "flex" "1 1 0"
                        , style "min-width" "0"
                        , style "padding" "8px 4px"
                        , style "font-size" "clamp(10px, 3.2vw, 0.9em)"
                        , style "letter-spacing" "0"
                        , style "line-height" "1.4"
                        , style "background-color" Color.primary
                        , style "color" "white"
                        , style "border" "none"
                        , style "border-radius" "6px"
                        , style "cursor" "pointer"
                        , style "font-family" "inherit"
                        , onClick (StartBotGame difficulty BotBegins)
                        , Dom.idToAttribute (Dom.id "bot-starts-button")
                        ]
                        [ text t.botStarts ]
                    , button
                        [ style "flex" "0 0 48px"
                        , style "padding" "8px 4px"
                        , style "font-size" "0.9em"
                        , style "letter-spacing" "0"
                        , style "background-color" Color.primary
                        , style "color" "white"
                        , style "border" "none"
                        , style "border-radius" "6px"
                        , style "cursor" "pointer"
                        , style "font-family" "inherit"
                        , onClick (StartBotGame difficulty RandomBegins)
                        , Dom.idToAttribute (Dom.id "random-starts-button")
                        ]
                        [ text t.randomStarts ]
                    ]

            Nothing ->
                text ""
        , button
            [ style "padding" "12px"
            , style "font-size" "1.1em"
            , style "font-weight" "600"
            , style "background-color" Color.danger
            , style "color" "white"
            , style "border" "none"
            , style "border-radius" "8px"
            , style "cursor" "pointer"
            , style "transition" "all 0.2s ease"
            , style "width" "100%"
            , style "margin-top" "10px"
            , onClick CancelBotDifficulty
            ]
            [ text t.back ]
        ]


viewDifficultyButton : UserConfig -> FrontendModel -> String -> BotDifficulty -> Html FrontendMsg
viewDifficultyButton ({ t, c } as userConfig) model label difficulty =
    button
        [ style "padding" "12px"
        , style "font-size" "0.8em"
        , style "font-family" "inherit"
        , style "background-color"
            (if model.selectedDifficulty == Just difficulty then
                Color.success

             else
                c.secondaryBackground
            )
        , style "color" "white"
        , style "border" "none"
        , style "border-radius" "8px"
        , style "cursor" "pointer"
        , style "transition" "all 0.2s ease"
        , style "width" "100%"
        , onClick (SelectBotDifficulty difficulty)
        , Dom.idToAttribute
            (Dom.id
                (case difficulty of
                    Easy ->
                        "difficulty-easy"

                    Medium ->
                        "difficulty-medium"

                    Hard ->
                        "difficulty-hard"

                    Elite ->
                        "difficulty-elite"
                )
            )
        ]
        [ text label ]


playerToString : Translation -> PlayerSide -> String
playerToString t player =
    case player of
        X ->
            t.playerX

        O ->
            t.playerO


viewStatusOnline : UserConfig -> FrontendModel -> FrontendOnlineGame -> Html FrontendMsg
viewStatusOnline ({ t, c } as userConfig) model game =
    let
        myTurn =
            game.selfSide == game.currentPlayer

        secondsLeft =
            Basics.max 0 ((Effect.Time.posixToMillis game.turnDeadline - Effect.Time.posixToMillis model.now + 999) // 1000)

        -- The server settles a turn within a second of its deadline: still nothing after 3 s, this phone is cut off
        cutOff =
            Effect.Time.posixToMillis model.now - Effect.Time.posixToMillis game.turnDeadline > 3000

        seatLine seat side isMe =
            div
                [ style "display" "flex"
                , style "align-items" "center"
                , style "justify-content" "space-between"
                , style "gap" "8px"
                , style "padding" "4px 10px"
                , style "border-radius" "10px"
                , style "background-color"
                    (if game.ending == Nothing && game.currentPlayer == side then
                        c.secondaryBackground

                     else
                        "transparent"
                    )
                ]
                [ div [ style "display" "flex", style "align-items" "center", style "gap" "8px", style "min-width" "0" ]
                    [ span [ class "game-symbol", style "font-size" "1.6em", style "font-weight" "bold", style "color" (sideColor side) ]
                        [ text
                            (case side of
                                X ->
                                    "X"

                                O ->
                                    "O"
                            )
                        ]
                    , span
                        [ style "overflow" "hidden"
                        , style "text-overflow" "ellipsis"
                        , style "white-space" "nowrap"
                        , Dom.idToAttribute
                            (Dom.id
                                (if isMe then
                                    "online-me"

                                 else
                                    "online-opponent"
                                )
                            )
                        ]
                        [ if isMe || String.isEmpty seat.ref then
                            text seat.name

                          else
                            span
                                [ onClick (OpenPlayerCard seat.ref seat.name seat.rating)
                                , style "cursor" "pointer"
                                , style "text-decoration" "underline dotted"
                                , style "text-underline-offset" "3px"
                                ]
                                [ text seat.name ]
                        ]
                    , if isMe then
                        span [ style "opacity" "0.6" ] [ text t.youTag ]

                      else if game.opponentAway then
                        span [ style "opacity" "0.6" ] [ text t.opponentAway ]

                      else
                        text ""
                    ]
                , span [ style "opacity" "0.8", style "white-space" "nowrap" ] [ text (Rating.label seat.rating) ]
                ]
    in
    div
        [ style "color" c.text
        , style "font-size" "0.7em"
        , style "display" "flex"
        , style "flex-direction" "column"
        , style "gap" "2px"
        ]
        [ seatLine game.opponent (GameLogic.nextPlayer game.selfSide) False
        , div
            [ style "display" "flex"
            , style "justify-content" "center"
            , style "align-items" "center"
            , style "gap" "10px"
            , style "min-height" "1.6em"
            ]
            (case game.ending of
                Just _ ->
                    [ text t.gameOver ]

                Nothing ->
                    [ text
                        (if cutOff then
                            t.opponentAway

                         else if myTurn then
                            t.yourTurn

                         else
                            t.enemyTurn
                        )
                    , span
                        [ Dom.idToAttribute (Dom.id "turn-timer")
                        , style "font-variant-numeric" "tabular-nums"
                        , style "color"
                            (if secondsLeft <= 10 then
                                Color.danger

                             else
                                c.text
                            )
                        , style "animation"
                            (if secondsLeft <= 10 && myTurn then
                                "pulse 1s infinite"

                             else
                                "none"
                            )
                        ]
                        [ text ("⏱ " ++ String.fromInt secondsLeft) ]
                    ]
            )
        , seatLine game.me game.selfSide True
        ]


sideColor : PlayerSide -> String
sideColor side =
    -- Same colours as the marks on the board
    case side of
        X ->
            Color.danger

        O ->
            Color.primary


viewStatusOffline : UserConfig -> FrontendOfflineGame -> GameMode -> Html FrontendMsg
viewStatusOffline ({ t, c } as userConfig) frontendGame mode =
    div
        [ style "margin" "10px 0"
        , style "color" c.text
        , style "font-size" "0.7em"
        ]
        [ div
            [ style "display" "flex"
            , style "justify-content" "center"
            , style "align-items" "center"
            , style "gap" "10px"
            ]
            [ text <|
                case frontendGame.gameResult of
                    Just Won ->
                        t.youWon

                    Just Lost ->
                        t.youLost

                    Just Draw ->
                        t.draw

                    Nothing ->
                        case frontendGame.winner of
                            Just winner ->
                                case mode of
                                    WithBot _ ->
                                        if frontendGame.selfSide == winner then
                                            t.youWon

                                        else
                                            t.youLost

                                    _ ->
                                        case winner of
                                            X ->
                                                t.playerXWins

                                            O ->
                                                t.playerOWins

                            Nothing ->
                                if isBigBoardComplete frontendGame.boards then
                                    t.draw

                                else
                                    case mode of
                                        WithBot _ ->
                                            if frontendGame.botIsPlaying then
                                                "🤖"

                                            else
                                                t.yourTurn

                                        WithFriend ->
                                            if frontendGame.currentPlayer == X then
                                                t.playerXTurn

                                            else
                                                t.playerOTurn

                                        _ ->
                                            ""
            , if frontendGame.botIsPlaying then
                viewThinkingIndicator

              else
                text ""
            ]
        ]


viewThinkingIndicator : Html msg
viewThinkingIndicator =
    div
        [ style "display" "inline-flex"
        , style "align-items" "center"
        , style "gap" "4px"
        ]
        [ div [ style "animation" "thinking 1s infinite" ] [ text "." ]
        , div [ style "animation" "thinking 1s infinite 0.3s" ] [ text "." ]
        , div [ style "animation" "thinking 1s infinite 0.6s" ] [ text "." ]
        ]


viewLanguageSelector : UserConfig -> FrontendModel -> Html FrontendMsg
viewLanguageSelector ({ t, c } as userConfig) model =
    div
        [ style "position" "absolute"
        , style "top" "calc(5px + env(safe-area-inset-top, 0px))"
        , style "right" "calc(20px + env(safe-area-inset-right, 0px))"
        , style "display" "flex"
        , style "gap" "10px"
        , style "align-items" "center"
        , style "background-color" (Color.withAlpha c.background 0.8)
        , style "padding" "6px"
        , style "border-radius" "10px"
        , style "backdrop-filter" "blur(10px)"
        , style "box-shadow" "0 2px 10px rgba(0, 0, 0, 0.1)"
        , style "z-index" "1000"
        ]
        [ viewDarkModeButton userConfig model
        , div [ style "width" "1px", style "height" "20px", style "background-color" c.border ] []
        , viewLanguageButton "FR" FR (model.localStorage.language == FR) (isDark model.localStorage.userPreference model.localStorage.systemMode)
        , viewLanguageButton "EN" EN (model.localStorage.language == EN) (isDark model.localStorage.userPreference model.localStorage.systemMode)
        ]


viewSoundButton : UserConfig -> FrontendModel -> Html FrontendMsg
viewSoundButton ({ t, c } as userConfig) model =
    div
        [ style "position" "absolute"
        , style "top" "calc(5px + env(safe-area-inset-top, 0px))"
        , style "left" "calc(20px + env(safe-area-inset-left, 0px))"
        , style "display" "flex"
        , style "gap" "10px"
        , style "align-items" "center"
        , style "background-color" (Color.withAlpha c.background 0.8)
        , style "padding" "6px"
        , style "border-radius" "10px"
        , style "backdrop-filter" "blur(10px)"
        , style "box-shadow" "0 2px 10px rgba(0, 0, 0, 0.1)"
        , style "z-index" "1000"
        ]
        [ button
            [ style "padding" "8px"
            , style "font-size" "1.1em"
            , style "background" "none"
            , style "border" "none"
            , style "cursor" "pointer"
            , style "display" "flex"
            , style "align-items" "center"
            , style "justify-content" "center"
            , style "font-family" "inherit"
            , style "color" c.textHover
            , style "transition" "all 0.2s ease"
            , onClick ToggleSound
            ]
            [ text
                (if model.localStorage.soundEnabled then
                    "🔊"

                 else
                    "🔇"
                )
            ]
        ]


viewDarkModeButton : UserConfig -> FrontendModel -> Html FrontendMsg
viewDarkModeButton ({ t, c } as userConfig) model =
    button
        [ style "padding" "8px"
        , style "font-size" "1.1em"
        , style "background" "none"
        , style "border" "none"
        , style "cursor" "pointer"
        , style "display" "flex"
        , style "align-items" "center"
        , style "justify-content" "center"
        , style "font-family" "inherit"
        , style "color" c.textHover
        , style "transition" "all 0.2s ease"
        , onClick ToggleDarkMode
        ]
        [ text
            (case model.localStorage.userPreference of
                DarkMode ->
                    "🌙"

                LightMode ->
                    "☀️"

                SystemMode ->
                    "🌓"
            )
        ]


viewLanguageButton : String -> Language -> Bool -> Bool -> Html FrontendMsg
viewLanguageButton label lang isActive isDark_ =
    button
        [ style "padding" "8px 12px"
        , style "font-size" "0.7em"
        , style "font-family" "inherit"
        , style "background-color"
            (if isActive then
                Color.primary

             else if isDark_ then
                Color.darkSecondaryBackground

             else
                Color.lightBorder
            )
        , style "color"
            (if isActive then
                "white"

             else if isDark_ then
                Color.darkText

             else
                Color.lightText
            )
        , style "border" "none"
        , style "border-radius" "6px"
        , style "cursor" "pointer"
        , style "transition" "all 0.2s ease"
        , onClick (ChangeLanguage lang)
        ]
        [ text label ]


refactoredVersionOfViewLanguageSelector : UserConfig -> Language -> Language -> Html FrontendMsg
refactoredVersionOfViewLanguageSelector { c } selectedLang lang =
    button
        [ style "padding" "8px 12px"
        , style "font-size" "0.7em"
        , style "font-family" "inherit"
        , style "background-color"
            (if selectedLang == lang then
                Color.primary

             else
                c.secondaryBackground
            )
        , style "color" c.text
        , style "border" "none"
        , style "border-radius" "6px"
        , style "cursor" "pointer"
        , style "transition" "all 0.2s ease"
        , onClick (ChangeLanguage lang)
        ]
        [ lang |> languageToString |> String.toUpper |> text ]


{-| Two people on one phone: whoever's turn it is plays here. The board only takes taps on selfSide's turn, so O
could never play (Charles, 25/12/2026: « Offline game doesn't work »).
-}
bothSidesPlayHere : FrontendOfflineGame -> FrontendOfflineGame
bothSidesPlayHere game =
    case game.opponent of
        FriendOpponent ->
            { game | selfSide = game.currentPlayer }

        BotOpponent _ ->
            game


viewBigBoard : UserConfig -> FrontendGameState a -> Bool -> Html FrontendMsg
viewBigBoard ({ t, c } as userConfig) frontendGame isBotTurn =
    let
        isOpponentTurn =
            frontendGame.selfSide /= frontendGame.currentPlayer

        isViewingHistory =
            frontendGame.currentMoveIndex < List.length frontendGame.moveHistory - 1

        shouldBlink : Bool
        shouldBlink =
            not isViewingHistory
                && ((isBotTurn && frontendGame.activeBoard == Nothing)
                        || (isOpponentTurn && frontendGame.activeBoard == Nothing)
                   )

        boards =
            frontendGame.boards

        boardStyle =
            [ style "display" "grid"
            , style "grid-template-columns" "repeat(3, 1fr)"
            , style "gap" "4px"
            , style "width" "100%"
            , style "aspect-ratio" "1/1"
            , style "margin" "0 auto"
            , style "padding" "4px"
            , style "background-color" c.border
            , style "border-radius" "12px"
            ]

        boardElements =
            List.indexedMap (viewSmallBoard userConfig frontendGame isBotTurn) boards

        blinkStyle =
            if shouldBlink then
                [ style "animation" "bigBoardBlink 1s ease-in-out infinite" ]

            else
                []
    in
    div
        (boardStyle ++ blinkStyle)
        boardElements


viewSmallBoard : UserConfig -> FrontendGameState a -> Bool -> Int -> SmallBoard -> Html FrontendMsg
viewSmallBoard ({ t, c } as userConfig) frontendGame isBotTurn boardIndex smallBoardData =
    let
        isActive =
            GameLogic.isSmallBoardActive frontendGame.activeBoard boardIndex smallBoardData

        isOpponentTurn =
            frontendGame.selfSide /= frontendGame.currentPlayer

        isViewingHistory =
            frontendGame.currentMoveIndex < List.length frontendGame.moveHistory - 1

        isClickable =
            isActive
                && not isBotTurn
                && not isOpponentTurn
                && not isViewingHistory

        borderColor =
            if isActive then
                Color.success

            else
                c.border

        backgroundColor =
            case smallBoardData.winner of
                Just X ->
                    Color.playerX

                Just O ->
                    Color.playerO

                Nothing ->
                    c.background

        cellStyle =
            [ style "box-shadow" ("inset 0 0 0 1px " ++ c.border) ]

        shouldBlink =
            not isViewingHistory
                && ((isActive && isBotTurn && frontendGame.activeBoard /= Nothing)
                        || (isActive && isOpponentTurn)
                   )

        cellElements =
            List.indexedMap (viewCell userConfig frontendGame boardIndex isClickable cellStyle) smallBoardData.cells

        blinkStyle =
            if shouldBlink then
                [ style "animation" "blink 1s ease-in-out infinite" ]

            else
                []
    in
    div
        ([ style "background-color" backgroundColor
         , style "border-radius" "8px"
         , style "display" "grid"
         , style "grid-template-columns" "repeat(3, 1fr)"
         , style "gap" "0"
         , style "padding" "4px"
         , style "aspect-ratio" "1/1"
         , style "box-shadow" ("0 0 0 2px " ++ borderColor)
         ]
            ++ blinkStyle
        )
        cellElements


viewCell : UserConfig -> FrontendGameState a -> Int -> Bool -> List (Attribute FrontendMsg) -> Int -> CellState -> Html FrontendMsg
viewCell ({ t, c } as userConfig) frontendGame boardIndex isClickable cellStyles cellIndex cellState =
    let
        ( symbol, textColor ) =
            case cellState of
                Empty ->
                    ( Html.text ""
                    , c.text
                    )

                Filled X ->
                    ( div [ style "width" "100%", style "height" "100%", style "position" "relative" ]
                        [ SvgIcons.x Color.danger ]
                    , Color.danger
                    )

                Filled O ->
                    ( div [ style "width" "100%", style "height" "100%", style "position" "relative" ]
                        [ SvgIcons.o Color.primary ]
                    , Color.primary
                    )

        isCellClickable =
            isClickable && cellState == Empty

        cursor =
            if isCellClickable then
                case frontendGame.currentPlayer of
                    X ->
                        "url(\"data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='24' height='24' viewBox='0 0 100 100' fill='none' stroke='%23dc3545' stroke-width='10' stroke-linecap='round'%3E%3Cline x1='20' y1='20' x2='80' y2='80'/%3E%3Cline x1='80' y1='20' x2='20' y2='80'/%3E%3C/svg%3E\") 12 12, pointer"

                    O ->
                        "url(\"data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='24' height='24' viewBox='0 0 100 100' fill='none' stroke='%230d6efd' stroke-width='10' stroke-linecap='round'%3E%3Ccircle cx='50' cy='50' r='35'/%3E%3C/svg%3E\") 12 12, pointer"

            else
                "default"

        cornerRadius =
            case cellIndex of
                0 ->
                    [ style "border-top-left-radius" "4px" ]

                2 ->
                    [ style "border-top-right-radius" "4px" ]

                6 ->
                    [ style "border-bottom-left-radius" "4px" ]

                8 ->
                    [ style "border-bottom-right-radius" "4px" ]

                _ ->
                    []

        isLastMove =
            case frontendGame.lastMove of
                Just move ->
                    move.boardIndex == boardIndex && move.cellIndex == cellIndex

                Nothing ->
                    False

        lastMoveHighlight =
            if isLastMove then
                [ style "box-shadow" "inset 0 0 0 2px #4CAF50"
                , style "background-color" (c.background ++ "CC") -- Add some transparency
                ]

            else
                []
    in
    div
        ([ style "width" "100%"
         , style "aspect-ratio" "1/1"
         , style "background-color" c.background
         , style "display" "flex"
         , style "align-items" "center"
         , style "justify-content" "center"
         , style "cursor" cursor
         , style "color" textColor
         , style "user-select" "none"
         , style "position" "relative"
         , Dom.idToAttribute (cellId boardIndex cellIndex)
         ]
            ++ cornerRadius
            ++ cellStyles
            ++ lastMoveHighlight
            ++ (if isCellClickable then
                    -- role and label: VoiceOver, and the iPhone test, find the playable cells
                    [ onClick (CellClicked { boardIndex = boardIndex, cellIndex = cellIndex })
                    , Html.Attributes.attribute "role" "button"
                    , Html.Attributes.attribute "aria-label" ("cell " ++ String.fromInt (boardIndex + 1) ++ "-" ++ String.fromInt (cellIndex + 1))
                    ]

                else
                    []
               )
        )
        [ symbol ]


cellId : Int -> Int -> HtmlId
cellId boardIndex cellIndex =
    "cell_" ++ String.fromInt boardIndex ++ "_" ++ String.fromInt cellIndex |> Dom.id


subscriptions : FrontendModel -> Subscription FrontendOnly FrontendMsg
subscriptions model =
    Subscription.batch
        [ LocalStorage.receiveLocalStorage ReceivedLocalStorage
        , Effect.Time.every (Duration.seconds 1) Tick
        , Native.subscription NativeEventReceived
        , case ( model.route, model.replay ) of
            ( ReplayRoute _, ReplayOpen replay ) ->
                if replay.playing then
                    Effect.Time.every (Duration.milliseconds 700) ReplayTick

                else
                    Subscription.none

            _ ->
                Subscription.none
        , if model.tutorialState == Nothing then
            Effect.Browser.Events.onKeyDown
                (D.map
                    (\key ->
                        case key of
                            "ArrowLeft" ->
                                KeyLeft

                            "ArrowRight" ->
                                KeyRight

                            _ ->
                                NoOp
                    )
                    (D.field "key" D.string)
                )

          else
            Subscription.none
        , if model.isDraggingDebugger then
            Subscription.batch
                [ Effect.Browser.Events.onMouseMove
                    (D.map2 DragDebugger
                        (D.field "clientX" D.float)
                        (D.field "clientY" D.float)
                    )
                , Effect.Browser.Events.onMouseUp
                    (D.succeed StopDraggingDebugger)
                ]

          else if model.isResizingDebugger then
            Subscription.batch
                [ Effect.Browser.Events.onMouseMove
                    (D.map2 ResizeDebugger
                        (D.field "clientX" D.float)
                        (D.field "clientY" D.float)
                    )
                , Effect.Browser.Events.onMouseUp
                    (D.succeed StopResizingDebugger)
                ]

          else
            Subscription.none
        ]


reconstructBoardFromMoves : List Move -> Int -> FrontendGameState a -> FrontendGameState a
reconstructBoardFromMoves moves upToIndex initialBoardState =
    let
        -- makeMove plays nothing once there is a winner: a finished game starts over without one
        freshBoard =
            { initialBoardState
                | boards = List.repeat 9 emptySmallBoard
                , currentMoveIndex = upToIndex
                , activeBoard = Nothing
                , lastMove = Nothing
                , currentPlayer = X
                , winner = Nothing
                , gameResult = Nothing
            }

        board =
            List.foldl
                (\move position -> GameLogic.makeMove position move position.currentPlayer)
                freshBoard
                (List.take (upToIndex + 1) moves)
    in
    -- Looking back does not reopen it
    { board | winner = initialBoardState.winner, gameResult = initialBoardState.gameResult }


switchPlayer : PlayerSide -> PlayerSide
switchPlayer player =
    case player of
        X ->
            O

        O ->
            X


viewRulesModal : UserConfig -> FrontendModel -> Html FrontendMsg
viewRulesModal ({ t, c } as userConfig) model =
    div
        (Modal.overlay
            ++ [ onClick ToggleRulesModal ]
        )
        [ div
            (Modal.container c
                ++ [ Html.Events.stopPropagationOn "click" (D.succeed ( NoOp, True )) ]
            )
            [ T.h2 c t.rulesTitle
            , T.pre c t.rulesText
            , div
                Layout.flexCenterWithGap
                [ button
                    (Button.primary userConfig
                        ++ [ onClick StartTutorial ]
                    )
                    [ text t.startTutorial ]
                , button
                    (Button.primary userConfig
                        ++ [ onClick ToggleRulesModal ]
                    )
                    [ text t.close ]
                ]
            ]
        ]


viewGameResultModal : UserConfig -> GameResult -> Html FrontendMsg
viewGameResultModal ({ t, c } as userConfig) gameResult =
    div
        Modal.overlay
        [ div
            (Modal.container c)
            [ T.h2 c
                (case gameResult of
                    Won ->
                        t.youWon

                    Lost ->
                        t.youLost

                    Draw ->
                        t.draw
                )
            , button
                (Button.primary userConfig
                    ++ [ onClick ReturnToMenu
                       , Dom.idToAttribute (Dom.id "back-to-menu-button")
                       ]
                )
                [ text t.backToMenu ]
            ]
        ]


{-| The end of a game between two people on one phone: who won, one more, or the menu. Not while they look back at
the moves (undo hides it).
-}
viewFriendResultModal : UserConfig -> FrontendOfflineGame -> Html FrontendMsg
viewFriendResultModal ({ t, c } as userConfig) game =
    let
        result =
            case game.winner of
                Just X ->
                    Just t.playerXWins

                Just O ->
                    Just t.playerOWins

                Nothing ->
                    if isBigBoardComplete game.boards then
                        Just t.draw

                    else
                        Nothing

        isLastMoveShown =
            game.currentMoveIndex >= List.length game.moveHistory - 1
    in
    case ( result, isLastMoveShown ) of
        ( Just title, True ) ->
            div
                Modal.overlay
                [ div
                    (Modal.container c)
                    [ T.h2 c title
                    , button
                        (Button.primary userConfig
                            ++ [ onClick StartGameWithFriend
                               , Dom.idToAttribute (Dom.id "friend-play-again")
                               ]
                        )
                        [ text t.playAgain ]
                    , button
                        (Button.secondary userConfig
                            ++ [ onClick ReturnToMenu
                               , Dom.idToAttribute (Dom.id "back-to-menu-button")
                               , style "margin-top" "12px"
                               ]
                        )
                        [ text t.backToMenu ]
                    ]
                ]

        _ ->
            text ""


viewLoadingScreen : UserConfig -> FrontendModel -> Html FrontendMsg
viewLoadingScreen { c } model =
    div
        (Container.fullscreen
            ++ Layout.flexCenter
            ++ [ style "z-index" "2"
               ]
            ++ (if model.isLoading then
                    Animation.fadeIn

                else
                    Animation.fadeOut
               )
        )
        [ div
            (Layout.flexColumnCenter
                ++ Animation.pulse
            )
            [ T.loadingTitle c "Ultimate"
            , T.loadingSubtitle c "Tic-Tac-Toe"
            , T.loadingAuthor c "By Charlon"
            ]
        ]


isDark : UserPreference -> Mode -> Bool
isDark preference systemMode =
    case preference of
        DarkMode ->
            True

        LightMode ->
            False

        SystemMode ->
            systemMode == Dark


viewProfileChip : UserConfig -> FrontendModel -> Html FrontendMsg
viewProfileChip ({ t, c } as userConfig) model =
    case model.me of
        Just me ->
            button
                [ onClick NavigateToAccount
                , Dom.idToAttribute (Dom.id "profile-chip")
                , style "display" "inline-flex"
                , style "align-items" "center"
                , style "gap" "8px"
                , style "padding" "8px 14px"
                , style "margin-bottom" "12px"
                , style "border-radius" "999px"
                , style "border" ("2px solid " ++ c.border)
                , style "background-color" c.background
                , style "color" c.text
                , style "font-family" "inherit"
                , style "font-size" "0.7em"
                , style "cursor" "pointer"
                , attribute "aria-label" (me.name ++ " " ++ Rating.label me.rating)
                ]
                [ span [] [ text (tierEmoji (Rating.tierFor me.rating)) ]
                , span [ style "max-width" "12em", style "overflow" "hidden", style "text-overflow" "ellipsis", style "white-space" "nowrap" ] [ text me.name ]
                , span [ style "opacity" "0.75" ] [ text (Rating.label me.rating) ]
                ]

        Nothing ->
            div [ style "height" "2.6em" ] []


tierEmoji : Rating.Tier -> String
tierEmoji tier =
    case tier of
        Rating.Unranked ->
            "🌱"

        Rating.Bronze ->
            "🥉"

        Rating.Silver ->
            "🥈"

        Rating.Gold ->
            "🥇"

        Rating.Platinum ->
            "💠"

        Rating.Diamond ->
            "💎"

        Rating.Master ->
            "👑"


viewOnlineResultModal : UserConfig -> FrontendModel -> FrontendOnlineGame -> GameEnding -> Html FrontendMsg
viewOnlineResultModal ({ t, c } as userConfig) model ({ id, opponent, rated, replayable } as onlineGame) ending =
    let
        delta =
            round ending.ratingAfter.value - round ending.ratingBefore.value

        tierBefore =
            Rating.tierFor ending.ratingBefore

        tierAfter =
            Rating.tierFor ending.ratingAfter

        tierRank tier =
            case tier of
                Rating.Unranked ->
                    0

                Rating.Bronze ->
                    1

                Rating.Silver ->
                    2

                Rating.Gold ->
                    3

                Rating.Platinum ->
                    4

                Rating.Diamond ->
                    5

                Rating.Master ->
                    6
    in
    div
        Modal.overlay
        [ div
            (Modal.container c ++ [ Dom.idToAttribute (Dom.id "online-result") ])
            [ T.h2 c
                (case ( ending.reason, ending.result ) of
                    ( ByAbort, _ ) ->
                        t.gameAborted

                    ( _, Won ) ->
                        t.youWon

                    ( _, Lost ) ->
                        t.youLost

                    ( _, Draw ) ->
                        t.draw
                )
            , case ( ending.reason, ending.result ) of
                ( ByAbort, _ ) ->
                    if rated then
                        T.text c t.gameAbortedNote

                    else
                        -- a friendly game says it once, below
                        text ""

                ( ByForfeit, Won ) ->
                    T.text c t.opponentResigned

                ( ByTimeout, Won ) ->
                    T.text c t.opponentTimedOut

                ( ByTimeout, Lost ) ->
                    T.text c t.youTimedOut

                _ ->
                    text ""
            , Tournament.View.resultPoints userConfig model onlineGame ending
            , if not rated then
                div [ style "margin" "16px 0", style "font-size" "0.7em", style "opacity" "0.8" ] [ text t.casualGame ]

              else
              div
                [ style "margin" "16px 0"
                , style "font-size" "0.9em"
                , style "display" "flex"
                , style "justify-content" "center"
                , style "align-items" "baseline"
                , style "gap" "10px"
                , Dom.idToAttribute (Dom.id "rating-change")
                ]
                [ span [] [ text (Rating.label ending.ratingAfter) ]
                , span
                    [ style "color"
                        (if delta > 0 then
                            c.success

                         else if delta < 0 then
                            c.danger

                         else
                            c.text
                        )
                    , style "font-size" "0.8em"
                    ]
                    [ text
                        ((if delta > 0 then
                            "+"

                          else
                            ""
                         )
                            ++ String.fromInt delta
                        )
                    ]
                ]
            , if not rated then
                text ""

              else if tierRank tierAfter > tierRank tierBefore then
                div [ style "margin-bottom" "16px", style "animation" "pulse 1.2s infinite" ]
                    [ text (tierEmoji tierAfter ++ " " ++ t.promoted ++ " " ++ tierName t tierAfter) ]

              else if tierRank tierAfter < tierRank tierBefore && tierAfter /= Rating.Unranked then
                div [ style "margin-bottom" "16px", style "opacity" "0.8" ]
                    [ text (tierEmoji tierAfter ++ " " ++ tierName t tierAfter) ]

              else
                text ""
            , if ending.xpGained == 0 then
                text ""

              else
                div [ style "margin" "0 0 18px", Dom.idToAttribute (Dom.id "xp-gained") ]
                    [ if Levels.levelOf ending.xpTotal > Levels.levelOf (ending.xpTotal - ending.xpGained) then
                        div [ style "margin-bottom" "8px", style "font-size" "0.8em", style "color" c.success, Dom.idToAttribute (Dom.id "level-up") ] [ text ("⬆️ " ++ t.levelUp) ]

                      else
                        text ""
                    , viewLevel userConfig ending.xpTotal (Just ending.xpGained)
                    ]
            , div [ style "display" "flex", style "flex-direction" "column", style "gap" "10px" ]
                [ if onlineGame.tournament /= Nothing then
                    Tournament.View.resultPrimary userConfig model onlineGame

                  else if rated then
                    button
                        (Button.primary userConfig
                            ++ [ onClick StartOnlineGame
                               , Dom.idToAttribute (Dom.id "play-again-button")
                               ]
                        )
                        [ text t.playAgain ]

                  else
                    button
                        (Button.primary userConfig
                            ++ [ onClick CreateChallenge
                               , Dom.idToAttribute (Dom.id "challenge-again-button")
                               ]
                        )
                        [ text t.challengeAgain ]
                , if onlineGame.tournament /= Nothing then
                    Tournament.View.backButton userConfig

                  else
                    Tournament.View.invitation userConfig model onlineGame
                , if replayable then
                    button
                        (Button.secondary userConfig
                            ++ [ onClick (OpenReplay id)
                               , Dom.idToAttribute (Dom.id "watch-again")
                               ]
                        )
                        [ text t.watchAgain ]

                  else
                    text ""
                , button
                    (Button.secondary userConfig
                        ++ [ onClick ReturnToMenu
                           , Dom.idToAttribute (Dom.id "back-to-menu-button")
                           ]
                    )
                    [ text t.backToMenu ]
                , if String.isEmpty opponent.ref then
                    text ""

                  else
                    button
                        [ onClick (OpenPlayerCard opponent.ref opponent.name opponent.rating)
                        , Dom.idToAttribute (Dom.id "result-opponent")
                        , style "background" "none"
                        , style "border" "none"
                        , style "color" c.text
                        , style "opacity" "0.7"
                        , style "font-family" "inherit"
                        , style "font-size" "0.6em"
                        , style "cursor" "pointer"
                        , style "text-decoration" "underline dotted"
                        , style "text-underline-offset" "3px"
                        ]
                        [ text (opponent.name ++ " · " ++ t.reportPlayer ++ " / " ++ t.blockPlayer) ]
                ]
            ]
        ]


viewTextInput : Theme -> { id : String, label : String, value : String, kind : String, onChange : String -> FrontendMsg, autocomplete : String } -> Html FrontendMsg
viewTextInput c field =
    div
        [ style "display" "flex"
        , style "flex-direction" "column"
        , style "align-items" "flex-start"
        , style "gap" "6px"
        , style "width" "100%"
        ]
        [ label [ for field.id, style "font-size" "0.7em" ] [ text field.label ]
        , input
            [ id field.id
            , type_ field.kind
            , value field.value
            , onInput field.onChange
            , attribute "autocomplete" field.autocomplete
            , attribute "autocapitalize" "off"
            , attribute "spellcheck" "false"
            , style "width" "100%"
            , style "box-sizing" "border-box"
            , style "padding" "12px"
            , style "border-radius" "8px"
            , style "border" ("1px solid " ++ c.border)
            , style "background-color" c.background
            , style "color" c.text
            , style "font-family" "inherit"
            , style "font-size" "16px"
            ]
            []
        ]


accountErrorText : Translation -> AccountError -> String
accountErrorText t error =
    case error of
        NameTaken ->
            t.errorNameTaken

        BadName ->
            t.errorBadName

        BadPassword ->
            t.errorBadPassword

        WrongCredentials ->
            t.errorWrongCredentials

        Locked ->
            t.errorLocked

        Busy ->
            t.errorBusy

        AlreadySignedIn ->
            t.errorAlreadySignedIn

        NotSignedIn ->
            t.errorNotSignedIn

        AppleFailed ->
            t.errorAppleFailed

        OtherApple ->
            t.errorOtherApple

        AppleElsewhere ->
            t.errorAppleElsewhere


viewAccount : UserConfig -> FrontendModel -> Html FrontendMsg
viewAccount ({ t, c } as userConfig) model =
    let
        form =
            model.accountForm

        errorLine =
            case form.error of
                Just error ->
                    div [ style "color" c.danger, style "font-size" "0.7em", Dom.idToAttribute (Dom.id "account-error") ] [ text (accountErrorText t error) ]

                Nothing ->
                    text ""

        submitAttrs enabled msg =
            if enabled && not form.waiting then
                [ onClick msg ]

            else
                Button.disabled

        -- Only the iPhone app has Apple's sheet (a build with the AppleSignIn plugin)
        appleAvailable =
            case model.native of
                Just info ->
                    info.platform == "ios" && info.apple

                Nothing ->
                    False

        appleButton op label htmlId =
            button
                (submitAttrs True (SignInWithApple op)
                    ++ [ Dom.idToAttribute (Dom.id htmlId)
                       , style "background" "#000"
                       , style "color" "#fff"
                       , style "border" "1px solid #fff"
                       , style "border-radius" "10px"
                       , style "min-height" "48px"
                       , style "padding" "0 16px"
                       , style "font-family" "-apple-system, BlinkMacSystemFont, 'Helvetica Neue', sans-serif"
                       , style "font-size" "17px"
                       , style "font-weight" "600"
                       , style "cursor" "pointer"
                       ]
                )
                [ text ("\u{F8FF} " ++ label) ]

        errorUnlessRenaming =
            if form.renaming == Nothing then
                errorLine

            else
                text ""
    in
    div
        (Container.card c
            ++ [ style "text-align" "center"
               , style "max-width" "420px"
               , style "width" "90%"
               , style "color" c.text
               , style "display" "flex"
               , style "flex-direction" "column"
               , style "gap" "14px"
               , style "margin" "64px 0 16px"
               ]
        )
        (case model.me of
            Nothing ->
                [ T.text c t.searching ]

            Just me ->
                [ T.h2 c t.accountTitle
                , viewProfileSummary userConfig model.now me

                -- Game Center's own page: only the iPhone app from version 1.2 on
                , if Maybe.map .gameCenter model.native == Just True then
                    button (Button.secondary userConfig ++ [ onClick ShowAchievements, Dom.idToAttribute (Dom.id "show-achievements") ]) [ text ("🏆 " ++ t.achievements) ]

                  else
                    text ""
                , case form.renaming of
                    Just newName ->
                        div [ style "display" "flex", style "flex-direction" "column", style "gap" "10px" ]
                            [ viewTextInput c { id = "rename-input", label = t.pseudoLabel, value = newName, kind = "text", onChange = UpdateRename, autocomplete = "nickname" }
                            , errorLine
                            , button (Button.primary userConfig ++ submitAttrs True RenameSubmitted ++ [ Dom.idToAttribute (Dom.id "rename-submit") ]) [ text t.save ]
                            , button (Button.secondary userConfig ++ [ onClick CancelRename ]) [ text t.cancelAbandon ]
                            ]

                    Nothing ->
                        button (Button.secondary userConfig ++ [ onClick StartRename, Dom.idToAttribute (Dom.id "rename-button") ]) [ text t.changePseudo ]
                , button (Button.secondary userConfig ++ [ onClick NavigateToMyGames, Dom.idToAttribute (Dom.id "my-games") ]) [ text t.myGames ]
                , if me.signedIn then
                    if form.confirmDelete then
                        div [ style "display" "flex", style "flex-direction" "column", style "gap" "10px" ]
                            (if me.hasPassword then
                                [ T.text c t.deleteAccountWarning
                                , viewTextInput c { id = "delete-password", label = t.passwordLabel, value = form.password, kind = "password", onChange = UpdateAccountPassword, autocomplete = "current-password" }
                                , errorUnlessRenaming
                                , button (Button.danger userConfig ++ submitAttrs (form.password /= "") DeleteAccountSubmitted ++ [ Dom.idToAttribute (Dom.id "delete-submit") ]) [ text t.deleteAccount ]
                                , button (Button.secondary userConfig ++ [ onClick (AskDeleteAccount False) ]) [ text t.cancelAbandon ]
                                ]

                             else
                                -- An account made with Apple: a fresh token of its Apple id erases it
                                [ T.text c t.deleteAccountWarning
                                , errorUnlessRenaming
                                , if appleAvailable then
                                    button (Button.danger userConfig ++ submitAttrs True (SignInWithApple AppleDelete) ++ [ Dom.idToAttribute (Dom.id "delete-apple") ]) [ text t.deleteWithApple ]

                                  else
                                    div [ style "font-size" "0.6em", style "opacity" "0.8" ] [ text t.deleteNeedsApple ]
                                , button (Button.secondary userConfig ++ [ onClick (AskDeleteAccount False) ]) [ text t.cancelAbandon ]
                                ]
                            )

                    else
                        div [ style "display" "flex", style "flex-direction" "column", style "gap" "10px" ]
                            [ T.text c t.signedInNote
                            , if me.apple then
                                div [ style "font-size" "0.6em", style "opacity" "0.8", Dom.idToAttribute (Dom.id "apple-linked") ] [ text ("\u{F8FF} " ++ t.appleLinked) ]

                              else if appleAvailable then
                                appleButton AppleIn t.appleLink "apple-link"

                              else
                                text ""
                            , if me.hasPassword then
                                text ""

                              else if me.apple && me.games == 0 && form.mode == LoginMode then
                                -- From the account the Apple sheet made by mistake, log in to the real one:
                                -- the Apple id goes along (owner 17/12/2026, « je retombe sur chloeguerin »)
                                div [ style "display" "flex", style "flex-direction" "column", style "gap" "8px", Dom.idToAttribute (Dom.id "apple-login") ]
                                    [ div [ style "font-size" "0.6em", style "opacity" "0.8" ] [ text t.appleLoginHint ]
                                    , viewTextInput c { id = "account-name", label = t.pseudoOrEmailLabel, value = form.name, kind = "text", onChange = UpdateAccountName, autocomplete = "username" }
                                    , viewTextInput c { id = "account-password", label = t.passwordLabel, value = form.password, kind = "password", onChange = UpdateAccountPassword, autocomplete = "current-password" }
                                    , button (Button.primary userConfig ++ submitAttrs (form.name /= "" && form.password /= "") AccountSubmitted ++ [ Dom.idToAttribute (Dom.id "account-submit") ]) [ text t.loginTitle ]
                                    , button (Button.secondary userConfig ++ [ onClick (SetAccountMode CreateAccountMode) ]) [ text t.cancelAbandon ]
                                    ]

                              else
                                div [ style "display" "flex", style "flex-direction" "column", style "gap" "8px", Dom.idToAttribute (Dom.id "set-password") ]
                                    [ if me.apple && me.games == 0 then
                                        button (Button.secondary userConfig ++ [ onClick (SetAccountMode LoginMode), Dom.idToAttribute (Dom.id "apple-have-account") ]) [ text t.appleHaveAccount ]

                                      else
                                        text ""
                                    , div [ style "font-size" "0.6em", style "opacity" "0.8" ] [ text t.setPasswordHint ]
                                    , viewTextInput c { id = "new-password", label = t.passwordLabel, value = form.password, kind = "password", onChange = UpdateAccountPassword, autocomplete = "new-password" }
                                    , button (Button.primary userConfig ++ submitAttrs (form.password /= "") SetPasswordSubmitted ++ [ Dom.idToAttribute (Dom.id "set-password-submit") ]) [ text t.setPasswordButton ]
                                    ]
                            , errorUnlessRenaming
                            , button (Button.secondary userConfig ++ submitAttrs True LogOut ++ [ Dom.idToAttribute (Dom.id "logout") ]) [ text t.logoutButton ]
                            , button
                                [ onClick (AskDeleteAccount True)
                                , Dom.idToAttribute (Dom.id "delete-account")
                                , style "background" "none"
                                , style "border" "none"
                                , style "color" c.danger
                                , style "font-family" "inherit"
                                , style "font-size" "0.6em"
                                , style "cursor" "pointer"
                                , style "text-decoration" "underline"
                                ]
                                [ text t.deleteAccount ]
                            ]

                  else
                    div [ style "display" "flex", style "flex-direction" "column", style "gap" "12px" ]
                        [ T.text c t.guestNote
                        , if appleAvailable then
                            div [ style "display" "flex", style "flex-direction" "column", style "gap" "6px" ]
                                [ appleButton AppleIn t.appleContinue "apple-sign-in"
                                , div [ style "font-size" "0.55em", style "opacity" "0.7" ] [ text t.appleHint ]
                                ]

                          else
                            text ""
                        , div [ style "display" "flex", style "gap" "8px", style "justify-content" "center" ]
                            [ viewModeTab userConfig (form.mode == CreateAccountMode) t.createAccount (SetAccountMode CreateAccountMode) "tab-create"
                            , viewModeTab userConfig (form.mode == LoginMode) t.loginTitle (SetAccountMode LoginMode) "tab-login"
                            ]
                        , viewTextInput c
                            { id = "account-name"
                            , label =
                                if form.mode == LoginMode then
                                    t.pseudoOrEmailLabel

                                else
                                    t.pseudoLabel
                            , value = form.name
                            , kind = "text"
                            , onChange = UpdateAccountName
                            , autocomplete = "username"
                            }
                        , viewTextInput c
                            { id = "account-password"
                            , label = t.passwordLabel
                            , value = form.password
                            , kind =
                                if form.passwordVisible then
                                    "text"

                                else
                                    "password"
                            , onChange = UpdateAccountPassword
                            , autocomplete =
                                if form.mode == LoginMode then
                                    "current-password"

                                else
                                    "new-password"
                            }
                        , button
                            [ onClick TogglePasswordVisibility
                            , style "align-self" "flex-start"
                            , style "background" "none"
                            , style "border" "none"
                            , style "color" c.text
                            , style "opacity" "0.7"
                            , style "font-family" "inherit"
                            , style "font-size" "0.6em"
                            , style "cursor" "pointer"
                            ]
                            [ text
                                (if form.passwordVisible then
                                    "🙈 " ++ t.hidePassword

                                 else
                                    "👁 " ++ t.showPassword
                                )
                            ]
                        , if form.mode == CreateAccountMode then
                            div [ style "font-size" "0.6em", style "opacity" "0.75" ] [ text t.createAccountHint ]

                          else
                            div [ style "font-size" "0.6em", style "opacity" "0.75" ] [ text t.loginHint ]
                        , errorLine
                        , button
                            (Button.primary userConfig
                                ++ submitAttrs (form.name /= "" && form.password /= "") AccountSubmitted
                                ++ [ Dom.idToAttribute (Dom.id "account-submit") ]
                            )
                            [ text
                                (if form.waiting then
                                    "…"

                                 else if form.mode == CreateAccountMode then
                                    t.createAccount

                                 else
                                    t.loginTitle
                                )
                            ]
                        ]
                , if List.isEmpty me.blocked then
                    text ""

                  else
                    div [ style "display" "flex", style "flex-direction" "column", style "gap" "6px", style "font-size" "0.65em", Dom.idToAttribute (Dom.id "blocked-players") ]
                        (div [ style "opacity" "0.8" ] [ text t.blockedPlayers ]
                            :: List.map
                                (\b ->
                                    div [ style "display" "flex", style "justify-content" "space-between", style "align-items" "center", style "gap" "8px" ]
                                        [ span [ style "overflow" "hidden", style "text-overflow" "ellipsis", style "white-space" "nowrap" ] [ text b.name ]
                                        , button
                                            [ onClick (UnblockPlayer b.ref)
                                            , style "background" "none"
                                            , style "border" ("1px solid " ++ c.border)
                                            , style "border-radius" "8px"
                                            , style "padding" "4px 10px"
                                            , style "color" c.text
                                            , style "font-family" "inherit"
                                            , style "font-size" "1em"
                                            , style "cursor" "pointer"
                                            ]
                                            [ text t.unblockPlayer ]
                                        ]
                                )
                                me.blocked
                        )
                , button (Button.secondary userConfig ++ [ onClick ReturnToMenu, Dom.idToAttribute (Dom.id "account-back") ]) [ text t.backToMenu ]
                , viewLegalLinks userConfig model
                ]
        )


{-| The privacy policy and the help page, as Tamalou's Settings and Profile
link them (App Store review). They open outside the game in the apps.
-}
viewLegalLinks : UserConfig -> FrontendModel -> Html FrontendMsg
viewLegalLinks { t, c } model =
    let
        suffix =
            case model.localStorage.language of
                EN ->
                    "#en"

                FR ->
                    ""

        link htmlId href label =
            a
                [ Html.Attributes.href (href ++ suffix)
                , target "_blank"
                , rel "noopener"
                , Dom.idToAttribute (Dom.id htmlId)
                , style "color" c.text
                , style "opacity" "0.7"
                ]
                [ text label ]
    in
    div [ style "display" "flex", style "flex-wrap" "wrap", style "justify-content" "center", style "gap" "10px 16px", style "font-size" "0.6em" ]
        [ link "privacy-link" "/privacy.html" t.privacyLink
        , link "support-link" "/support.html" t.supportLink
        , button
            [ onClick (OpenFeedback "")
            , Dom.idToAttribute (Dom.id "feedback-link")
            , style "background" "none"
            , style "border" "none"
            , style "padding" "0"
            , style "font" "inherit"
            , style "cursor" "pointer"
            , style "color" c.text
            , style "opacity" "0.7"
            , style "text-decoration" "underline"
            ]
            [ text t.feedbackLink ]
        ]


viewModeTab : UserConfig -> Bool -> String -> FrontendMsg -> String -> Html FrontendMsg
viewModeTab { c } selected label msg htmlId =
    button
        [ onClick msg
        , Dom.idToAttribute (Dom.id htmlId)
        , style "flex" "1"
        , style "padding" "10px 6px"
        , style "border-radius" "8px"
        , style "border" ("1px solid " ++ c.border)
        , style "background-color"
            (if selected then
                c.primary

             else
                c.background
            )
        , style "color"
            (if selected then
                "white"

             else
                c.text
            )
        , style "font-family" "inherit"
        , style "font-size" "0.6em"
        , style "cursor" "pointer"
        ]
        [ text label ]


{-| My level and the way to the next one; after a game, what it just gave.
-}
viewLevel : UserConfig -> Int -> Maybe Int -> Html FrontendMsg
viewLevel { t, c } xp gained =
    let
        { level, done, needed } =
            Levels.progress xp
    in
    div [ style "width" "100%", style "max-width" "260px", style "margin" "0 auto", style "font-size" "0.65rem" ]
        [ div [ style "display" "flex", style "justify-content" "space-between", style "margin-bottom" "6px" ]
            [ span [] [ text (t.level ++ " " ++ String.fromInt level) ]
            , case gained of
                Just amount ->
                    span [ style "color" c.success ] [ text ("+" ++ String.fromInt amount ++ " XP") ]

                Nothing ->
                    span [ style "opacity" "0.7" ] [ text (String.fromInt done ++ "/" ++ String.fromInt needed ++ " XP") ]
            ]
        , div [ style "height" "8px", style "border-radius" "4px", style "overflow" "hidden", style "background" "rgba(128, 128, 128, 0.3)" ]
            [ div
                [ style "height" "100%"
                , style "border-radius" "4px"
                , style "background" c.success
                , style "width" (String.fromFloat (100 * toFloat done / toFloat needed) ++ "%")
                ]
                []
            ]
        ]


gamesLine : Translation -> { a | games : Int, wins : Int, draws : Int, losses : Int } -> String
gamesLine t figures =
    String.fromInt figures.games
        ++ " "
        ++ (if figures.games == 1 then
                t.gamePlayed

            else
                t.gamesPlayed
           )
        ++ " · "
        ++ resultsLine t figures


resultsLine : Translation -> { a | wins : Int, draws : Int, losses : Int } -> String
resultsLine t { wins, draws, losses } =
    [ ( wins, t.winsShort ), ( draws, t.drawsShort ), ( losses, t.lossesShort ) ]
        |> List.map (\( count, label ) -> String.fromInt count ++ "\u{00A0}" ++ label)
        |> String.join " · "


viewCurve : UserConfig -> Effect.Time.Posix -> List CurvePoint -> Html FrontendMsg
viewCurve { t, c } now curve =
    Curve.view c
        { ago = \at -> History.View.ago t now (Effect.Time.millisToPosix (at * 1000))
        , label = t.ratingCurve
        , empty = t.curveLater
        }
        curve


viewProfileSummary : UserConfig -> Effect.Time.Posix -> MyProfile -> Html FrontendMsg
viewProfileSummary ({ t, c } as userConfig) now me =
    let
        tier =
            Rating.tierFor me.rating
    in
    div [ style "display" "flex", style "flex-direction" "column", style "gap" "6px", style "font-size" "0.75em" ]
        [ div [ style "font-size" "1.3em", Dom.idToAttribute (Dom.id "account-name-shown") ] [ text me.name ]
        , div [] [ text (tierEmoji tier ++ " " ++ tierName t tier ++ " · " ++ Rating.label me.rating) ]
        , case Rating.nextTierAt me.rating of
            Just ( next, at ) ->
                div [ style "opacity" "0.7", style "font-size" "0.85em" ] [ text (tierName t next ++ " " ++ t.at ++ " " ++ String.fromInt at) ]

            Nothing ->
                if Rating.isProvisional me.rating then
                    div [ style "opacity" "0.7", style "font-size" "0.85em" ] [ text t.provisionalNote ]

                else
                    text ""
        , div [ style "opacity" "0.8", style "font-size" "0.85em" ]
            [ text (gamesLine t me) ]
        , div [ style "margin" "6px 0", Dom.idToAttribute (Dom.id "my-level") ] [ viewLevel userConfig me.xp Nothing ]
        , div [ style "width" "100%", style "max-width" "320px", style "margin" "4px auto", Dom.idToAttribute (Dom.id "my-curve") ] [ viewCurve userConfig now me.curve ]
        , case me.rank of
            Just rank ->
                div [ style "font-size" "0.85em" ] [ text ("#" ++ String.fromInt rank ++ " " ++ t.inLeaderboard) ]

            Nothing ->
                text ""
        ]


{-| The block shows at once; the backend's profile confirms it. -}
setBlocked : String -> String -> Bool -> FrontendModel -> FrontendModel
setBlocked ref name on model =
    let
        others me =
            List.filter (\b -> b.ref /= ref) me.blocked
    in
    { model
        | me =
            model.me
                |> Maybe.map
                    (\me ->
                        { me
                            | blocked =
                                if on then
                                    { ref = ref, name = name } :: others me

                                else
                                    others me
                        }
                    )
    }


{-| Their level, their figures, their curve and my own games against them. The room is kept while the server answers:
the buttons under it must not move under a finger.
-}
viewPlayerDetails : UserConfig -> Effect.Time.Posix -> Maybe PlayerDetails -> Html FrontendMsg
viewPlayerDetails ({ t } as userConfig) now maybeDetails =
    div
        [ style "min-height" "210px"
        , style "display" "flex"
        , style "flex-direction" "column"
        , style "justify-content" "center"
        , style "gap" "10px"
        , style "font-size" "0.65rem"
        , style "line-height" "1.5"
        , Dom.idToAttribute (Dom.id "player-details")
        ]
        (case maybeDetails of
            Nothing ->
                [ text "…" ]

            Just details ->
                [ viewLevel userConfig details.xp Nothing
                , div [ style "opacity" "0.8", Dom.idToAttribute (Dom.id "player-figures") ] [ text (gamesLine t details) ]
                , viewCurve userConfig now details.curve
                , if details.against.wins + details.against.draws + details.against.losses == 0 then
                    text ""

                  else
                    div [ Dom.idToAttribute (Dom.id "player-against") ] [ text (t.againstYou ++ resultsLine t details.against) ]
                ]
        )


{-| Another player's card: their rating, Report (with a reason) and Block.
Opened from the opponent's name in a game, the results and the leaderboard.
-}
viewPlayerCard : UserConfig -> FrontendModel -> PlayerCard -> Html FrontendMsg
viewPlayerCard ({ t, c } as userConfig) model card =
    let
        blocked =
            model.me
                |> Maybe.map (.blocked >> List.any (\b -> b.ref == card.ref))
                |> Maybe.withDefault False

        known =
            Friends.View.presenceOf card.ref model

        followed =
            known |> Maybe.map .followed |> Maybe.withDefault False

        tier =
            Rating.tierFor card.rating

        column =
            div [ style "display" "flex", style "flex-direction" "column", style "gap" "10px" ]

        note content =
            div [ style "font-size" "0.65em", style "opacity" "0.8" ] [ text content ]

        -- Two buttons share a line, so that the whole card holds on a small screen
        pair =
            div [ style "display" "grid", style "grid-template-columns" "repeat(auto-fit, minmax(88px, 1fr))", style "gap" "10px" ]

        half =
            [ style "padding" "10px 4px", style "font-size" "0.7em" ]

        blockButton =
            button
                (Button.secondary userConfig
                    ++ half
                    ++ [ onClick (BlockPlayer (not blocked)), Dom.idToAttribute (Dom.id "block-button") ]
                )
                [ text
                    (if blocked then
                        t.unblockPlayer

                     else
                        t.blockPlayer
                    )
                ]

        closeButton label =
            button (Button.primary userConfig ++ [ onClick ClosePlayerCard, Dom.idToAttribute (Dom.id "player-card-close") ]) [ text label ]

        reason htmlId label why =
            button (Button.secondary userConfig ++ [ onClick (ReportPlayer why), Dom.idToAttribute (Dom.id htmlId) ]) [ text label ]
    in
    div (Modal.overlay ++ [ onClick ClosePlayerCard ])
        [ div
            (Modal.container c
                ++ [ Html.Events.stopPropagationOn "click" (D.succeed ( NoOp, True ))
                   , Dom.idToAttribute (Dom.id "player-card")
                   , style "max-width" "340px"
                   , style "width" "86%"
                   , style "box-sizing" "border-box"
                   , style "color" c.text
                   ]
            )
            [ div [ style "font-size" "1.1em", style "overflow-wrap" "anywhere", Dom.idToAttribute (Dom.id "player-card-name") ] [ text card.name ]
            , div [ style "font-size" "0.75em", style "opacity" "0.85", style "margin" "6px 0 16px" ]
                [ text (tierEmoji tier ++ " " ++ tierName t tier ++ " · " ++ Rating.label card.rating) ]
            , case card.step of
                CardMain ->
                    column
                        [ if blocked then
                            note t.blockExplain

                          else
                            viewPlayerDetails userConfig model.now card.details
                        , if blocked then
                            text ""

                          else
                            pair
                                [ if known |> Maybe.map (\row -> row.presence == PresenceOnline) |> Maybe.withDefault False then
                                    button (Button.primary userConfig ++ half ++ [ onClick (InvitePlayer card.ref), Dom.idToAttribute (Dom.id "card-invite") ]) [ text t.invite ]

                                  else
                                    text ""
                                , button
                                    (Button.primary userConfig ++ half ++ [ onClick (FollowPlayer card.ref (not followed)), Dom.idToAttribute (Dom.id "card-follow") ])
                                    [ text
                                        (if followed then
                                            t.unfollow

                                         else
                                            t.follow
                                        )
                                    ]
                                ]
                        , pair
                            [ button (Button.secondary userConfig ++ half ++ [ onClick ShowReportReasons, Dom.idToAttribute (Dom.id "report-button") ]) [ text t.reportPlayer ]
                            , blockButton
                            ]
                        , closeButton t.close
                        ]

                CardReasons ->
                    column
                        [ note t.reportWhy
                        , reason "report-offensive" t.reportOffensiveName OffensiveName
                        , reason "report-cheating" t.reportCheating Cheating
                        , reason "report-other" t.reportOther OtherReason
                        , button (Button.secondary userConfig ++ [ onClick ClosePlayerCard ]) [ text t.cancelAbandon ]
                        ]

                CardReported ->
                    column
                        [ div [ style "font-size" "0.75em", Dom.idToAttribute (Dom.id "report-thanks") ] [ text t.reportThanks ]
                        , if blocked then
                            note t.blockExplain

                          else
                            text ""
                        , blockButton
                        , closeButton t.close
                        ]
            ]
        ]


viewLeaderboard : UserConfig -> FrontendModel -> Html FrontendMsg
viewLeaderboard ({ t, c } as userConfig) model =
    let
        row r =
            tr
                ([ style "background-color"
                    (if r.isMe then
                        c.secondaryBackground

                     else
                        "transparent"
                    )
                 , style "font-weight"
                    (if r.isMe then
                        "bold"

                     else
                        "normal"
                    )
                 ]
                    ++ (if r.isMe || String.isEmpty r.ref then
                            []

                        else
                            [ onClick (OpenPlayerCard r.ref r.name r.rating), style "cursor" "pointer" ]
                       )
                )
                [ td [ style "padding" "6px 4px", style "text-align" "right", style "opacity" "0.7" ] [ text (String.fromInt r.rank) ]
                , td [ style "padding" "6px 4px" ] [ text (tierEmoji (Rating.tierFor r.rating)) ]
                , td
                    [ style "padding" "6px 4px"
                    , style "text-align" "left"
                    , style "max-width" "9em"
                    , style "overflow" "hidden"
                    , style "text-overflow" "ellipsis"
                    , style "white-space" "nowrap"
                    ]
                    [ text r.name ]
                , td [ style "padding" "6px 4px", style "text-align" "right" ] [ text (Rating.label r.rating) ]
                ]
    in
    div
        (Container.card c
            ++ [ style "text-align" "center"
               , style "max-width" "460px"
               , style "width" "92%"
               , style "color" c.text
               , style "max-height" "calc(100dvh - 90px)"
               , style "margin-top" "64px"
               , style "box-sizing" "border-box"
               , style "display" "flex"
               , style "flex-direction" "column"
               , style "gap" "12px"
               ]
        )
        [ T.h2 c t.leaderboardTitle
        , case model.leaderboard of
            Nothing ->
                T.text c "…"

            Just board ->
                div [ style "overflow-y" "auto", style "min-height" "0", style "flex" "1" ]
                    [ table [ style "width" "100%", style "border-collapse" "collapse", style "font-size" "0.65em", Dom.idToAttribute (Dom.id "leaderboard-table") ]
                        [ tbody []
                            (List.map row board.top
                                ++ (case board.me of
                                        Just me ->
                                            if me.rank > 100 then
                                                [ tr [] [ td [ colspan 4, style "opacity" "0.5" ] [ text "…" ] ], row me ]

                                            else
                                                []

                                        Nothing ->
                                            []
                                   )
                            )
                        ]
                    ]
        , case ( model.leaderboard |> Maybe.andThen .me, model.me ) of
            ( Nothing, Just _ ) ->
                div [ style "font-size" "0.6em", style "opacity" "0.75" ] [ text t.leaderboardHowTo ]

            _ ->
                text ""
        , button (Button.secondary userConfig ++ [ onClick ReturnToMenu, Dom.idToAttribute (Dom.id "leaderboard-back") ]) [ text t.backToMenu ]
        ]



-- FEEDBACK AND UPDATES


{-| Shaking the phone opens it with the picture native.js took; "Report a
problem" (My profile) without one. A shake while it's open changes nothing.
-}
openFeedback : String -> FrontendModel -> ( FrontendModel, Command FrontendOnly ToBackend FrontendMsg )
openFeedback shot model =
    case model.feedback of
        Just form ->
            if form.step == FeedbackSent then
                ( { model | feedback = Just { text = "", shot = shot, sketch = "", motion = "", step = FeedbackWriting } }, Native.requestDiag )

            else
                ( model, Command.none )

        Nothing ->
            ( { model | feedback = Just { text = "", shot = shot, sketch = "", motion = "", step = FeedbackWriting } }
            , Command.batch [ Native.haptic "MEDIUM", Native.requestDiag ]
            )


{-| What goes with the words: where the player was and which app. -}
feedbackContext : FrontendModel -> String
feedbackContext model =
    let
        page =
            case model.route of
                HomeRoute ->
                    "accueil"

                GameRoute OnlineGameMode ->
                    "partie en ligne"

                GameRoute (WithBot _) ->
                    "partie contre l'ordi"

                GameRoute _ ->
                    "partie à deux"

                AdminRoute ->
                    "admin"

                TutorialRoute ->
                    "tutoriel"

                AccountRoute ->
                    "mon profil"

                LeaderboardRoute ->
                    "classement"

                MyGamesRoute ->
                    "mes parties"

                FriendsRoute ->
                    "amis"

                TournamentRoute ->
                    "tournoi"

                ReplayRoute _ ->
                    "revoir une partie"

        installed =
            case model.native of
                Just info ->
                    info.platform ++ " " ++ info.app.version ++ " (build " ++ String.fromInt info.app.build ++ ", " ++ info.app.channel ++ ")"

                Nothing ->
                    "site web"
    in
    String.join "\n"
        ([ "page : " ++ page
        , "appli : " ++ installed
        , "langue : " ++ languageToString model.localStorage.language
        , "profil affiché : "
            ++ (case model.me of
                    Just me ->
                        "« " ++ me.name ++ " » " ++ Rating.label me.rating
                            ++ (if me.signedIn then
                                    ", compte"

                                else
                                    ", invité"
                               )
                            ++ (if me.apple then
                                    ", Apple"

                                else
                                    ""
                               )

                    Nothing ->
                        "aucun"
               )
        , "en file d'attente : "
            ++ (if model.inMatchmaking then
                    "oui"

                else
                    "non"
               )
        ]
        ++ (case model.feedback |> Maybe.map .motion of
                Just motion ->
                    if motion == "" then
                        []

                    else
                        [ "secousse : " ++ motion ]

                Nothing ->
                    []
           ))


viewFeedback : UserConfig -> FeedbackForm -> Html FrontendMsg
viewFeedback ({ t, c } as userConfig) form =
    div
        (Modal.overlay ++ [ style "z-index" "3000" ])
        [ div
            (Modal.container c
                ++ [ Dom.idToAttribute (Dom.id "feedback")
                   , style "width" "min(92vw, 420px)"
                   , style "box-sizing" "border-box"
                   , style "padding" "22px"
                   , style "max-height" "94vh"
                   , style "overflow-y" "auto"
                   ]
            )
            (case form.step of
                FeedbackSent ->
                    [ T.h2 c t.feedbackThanks
                    , button (Button.primary userConfig ++ [ onClick CloseFeedback, Dom.idToAttribute (Dom.id "feedback-ok") ]) [ text "OK" ]
                    ]

                _ ->
                    [ T.h2 c t.feedbackTitle
                    , if form.shot /= "" then
                        -- Charles, 15/12/2026: « je dois pouvoir dessiner sur l'image pour être plus précis sur ce qui va pas »
                        div []
                            [ div [ style "font-size" "0.85em", style "color" c.text, style "margin-bottom" "8px" ] [ text t.feedbackDraw ]
                            , node "morpion-sketch"
                                [ attribute "src" form.shot
                                , attribute "undo-label" t.feedbackUndo
                                , Html.Events.on "sketch" (D.map UpdateFeedbackSketch (D.at [ "detail" ] D.string))
                                , Dom.idToAttribute (Dom.id "feedback-sketch")
                                , style "color" c.text
                                ]
                                []
                            ]

                      else
                        div [ style "font-size" "0.8em", style "opacity" "0.8", style "color" c.text, style "text-align" "left" ] [ text t.feedbackHint ]
                    , textarea
                        [ value form.text
                        , onInput UpdateFeedbackText
                        , placeholder t.feedbackPlaceholder
                        , maxlength 2000
                        , rows
                            (if form.shot /= "" then
                                3

                             else
                                5
                            )
                        , Dom.idToAttribute (Dom.id "feedback-text")
                        , style "width" "100%"
                        , style "box-sizing" "border-box"
                        , style "margin" "14px 0"
                        , style "padding" "10px"
                        , style "border-radius" "10px"
                        , style "border" ("1px solid " ++ c.border)
                        , style "font-size" "16px"
                        , style "font-family" "inherit"
                        , style "background-color" c.secondaryBackground
                        , style "color" c.text
                        ]
                        []
                    , div Layout.flexCenterWithGap
                        [ button
                            (Button.secondary userConfig ++ [ onClick CloseFeedback, Dom.idToAttribute (Dom.id "feedback-cancel") ])
                            [ text t.feedbackCancel ]
                        , button
                            (Button.primary userConfig
                                ++ [ onClick SendFeedback
                                   , Dom.idToAttribute (Dom.id "feedback-send")
                                   , disabled (form.step == FeedbackSending || (String.trim form.text == "" && form.shot == ""))
                                   ]
                            )
                            [ text t.feedbackSend ]
                        ]
                    ]
            )
        ]


{-| Full screen, over everything but the feedback window; "Later" hides it
until the next launch.
-}
viewUpdatePopup : UserConfig -> FrontendModel -> Html FrontendMsg
viewUpdatePopup ({ t, c } as userConfig) model =
    case ( model.updateDismissed, model.native |> Maybe.andThen (\info -> AppVersions.updateFor info.platform info.app) ) of
        ( False, Just url ) ->
            div
                [ Dom.idToAttribute (Dom.id "update-window")
                , style "position" "fixed"
                , style "inset" "0"
                , style "z-index" "2500"
                , style "background-color" c.background
                , style "display" "flex"
                , style "flex-direction" "column"
                , style "align-items" "center"
                , style "justify-content" "center"
                , style "padding" "max(24px, env(safe-area-inset-top)) 28px max(24px, env(safe-area-inset-bottom))"
                , style "box-sizing" "border-box"
                , style "text-align" "center"
                , style "color" c.text
                ]
                [ button
                    [ onClick DismissUpdate
                    , Dom.idToAttribute (Dom.id "update-later")
                    , attribute "aria-label" t.updateLater
                    , style "position" "absolute"
                    , style "top" "max(16px, env(safe-area-inset-top))"
                    , style "right" "16px"
                    , style "background" "none"
                    , style "border" "none"
                    , style "font-size" "28px"
                    , style "color" c.text
                    , style "opacity" "0.6"
                    , style "cursor" "pointer"
                    ]
                    [ text "✕" ]
                , div [ style "font-size" "64px", style "margin-bottom" "12px" ] [ text "🎁" ]
                , T.h2 c t.updateTitle
                , div [ style "max-width" "340px", style "margin" "8px 0 28px", style "font-size" "1.05em" ] [ text t.updateBody ]
                , a
                    (Button.primary userConfig
                        ++ [ href url
                           , target "_blank"
                           , rel "noopener"
                           , Dom.idToAttribute (Dom.id "update-button")
                           , style "font-size" "1.3em"
                           , style "padding" "18px 44px"
                           , style "text-decoration" "none"
                           , style "display" "inline-block"
                           ]
                    )
                    [ text t.updateButton ]
                ]

        _ ->
            text ""
