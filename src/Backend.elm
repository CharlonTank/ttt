module Backend exposing (..)

import Accounts
import Admins
import Duration
import Effect.Command as Command exposing (BackendOnly, Command)
import Effect.Lamdera exposing (ClientId, SessionId)
import Effect.Subscription as Subscription exposing (Subscription)
import Effect.Time
import Feedback
import Friends
import History
import Lamdera
import Ladder
import Push
import Random
import SeqDict
import Tournament
import Tournament.Rules
import Types exposing (..)


app =
    Effect.Lamdera.backend
        Lamdera.broadcast
        Lamdera.sendToFrontend
        app_


app_ =
    { init = init
    , update = update
    , updateFromFrontend = updateFromFrontend
    , subscriptions = subscriptions
    }


subscriptions : BackendModel -> Subscription BackendOnly BackendMsg
subscriptions _ =
    Subscription.batch
        [ Effect.Lamdera.onDisconnect ClientDisconnected
        , Effect.Lamdera.onConnect ClientConnected
        , Effect.Time.every (Duration.seconds 1) BackendTick
        ]


init : ( BackendModel, Command BackendOnly ToFrontend BackendMsg )
init =
    ( { now = Effect.Time.millisToPosix 0
      , seed = Random.initialSeed 89137219321
      , guests = SeqDict.empty
      , accounts = SeqDict.empty
      , signedIn = SeqDict.empty
      , loginFailures = SeqDict.empty
      , bots = SeqDict.empty
      , queue = []
      , games = SeqDict.empty
      , finishedGames = SeqDict.empty
      , connections = SeqDict.empty
      , pushDevices = SeqDict.empty
      , remindersSent = SeqDict.empty
      , challenges = SeqDict.empty
      , blocks = SeqDict.empty
      , reports = []
      , feedbacks = []
      , nextFeedbackId = 1
      , trusted = []
      , admins = []
      , appleIds = SeqDict.empty
      , history = []
      , follows = SeqDict.empty
      , invitedAt = SeqDict.empty
      , tournament = Tournament.Rules.init
      }
    , Command.none
    )


update : BackendMsg -> BackendModel -> ( BackendModel, Command BackendOnly ToFrontend BackendMsg )
update msg model =
    case msg of
        NoOpBackendMsg ->
            ( model, Command.none )

        ClientConnected sessionId clientId ->
            Ladder.connected sessionId clientId (Push.forgetVisit (Ladder.keyOf sessionId model) model)

        ClientDisconnected sessionId clientId ->
            Ladder.disconnected sessionId clientId model

        BackendTick now ->
            let
                ( model2, cmd ) =
                    Ladder.tick now model

                ( model3, tournamentCmd ) =
                    Tournament.tick model2
            in
            ( model3, Command.batch [ cmd, tournamentCmd ] )

        BotAcceptsDue code ->
            Friends.botAccepts code model

        BotMoveDue gameId moveCount ->
            Ladder.botMoveDue gameId moveCount model

        PushAnswered sessionId token result ->
            ( Push.answered sessionId token result model, Command.none )

        FeedbackShotFetched clientId id result ->
            Feedback.shotFetched clientId id result model

        AppleChecked sessionId op result ->
            Accounts.appleChecked sessionId op result model |> pinAdmins sessionId


updateFromFrontend : SessionId -> ClientId -> ToBackend -> BackendModel -> ( BackendModel, Command BackendOnly ToFrontend BackendMsg )
updateFromFrontend sessionId clientId msg model =
    case msg of
        NoOpToBackend ->
            ( model, Command.none )

        HelloToBackend ->
            -- Sent by every page load: profile, queue and game state, even when the
            -- websocket was kept across a deploy and no ClientConnected came
            Ladder.connected sessionId clientId (Push.forgetVisit (Ladder.keyOf sessionId model) model)
                |> (\( model2, cmd ) -> ( model2, Command.batch [ cmd, Friends.sendList sessionId model2, Friends.pendingInvite sessionId model2 ] ))
                |> (\( model2, cmd ) -> Tournament.handle sessionId clientId TournamentInfo model2 |> Tuple.mapSecond (\cmd2 -> Command.batch [ cmd, cmd2 ]))

        RequestBackendModelToBackend ->
            -- The backend model holds every account and every session id: it is not
            -- sent to anyone until the admin page sits behind a verified login.
            ( model, Command.none )

        JoinMatchmakingToBackend ->
            Ladder.join sessionId (Tournament.stopSearch (Ladder.keyOf sessionId model) model)

        LeaveMatchmakingToBackend ->
            Ladder.leave sessionId model

        MakeMoveToBackend gameId move ->
            Ladder.move sessionId gameId move model

        AbandonGameToBackend gameId ->
            Ladder.abandon sessionId gameId model

        RegisterToBackend name password ->
            Accounts.register sessionId name password model |> pinAdmins sessionId

        LoginToBackend name password ->
            Accounts.login sessionId name password model |> pinAdmins sessionId

        LogoutToBackend ->
            Accounts.logout sessionId model

        DeleteAccountToBackend password ->
            Accounts.delete sessionId password model

        AppleToBackend op token ->
            Accounts.apple sessionId op token model

        SetPasswordToBackend password ->
            Accounts.setPassword sessionId password model

        RenameToBackend name ->
            case Ladder.rename sessionId name model of
                Ok ( model2, cmd ) ->
                    ( model2
                    , Command.batch [ cmd, Effect.Lamdera.sendToFrontend clientId (AccountResultToFrontend OpRename Nothing) ]
                    )

                Err error ->
                    ( model, Effect.Lamdera.sendToFrontend clientId (AccountResultToFrontend OpRename (Just error)) )

        RequestLeaderboardToBackend ->
            ( model, Effect.Lamdera.sendToFrontend clientId (LeaderboardToFrontend (Ladder.leaderboard sessionId model)) )

        RequestMyGamesToBackend ->
            ( model
            , Effect.Lamdera.sendToFrontend clientId
                (MyGamesToFrontend (History.gamesOf (Ladder.keyOf sessionId model) model.history))
            )

        RequestReplayToBackend gameId ->
            -- A game that isn't kept and a game of other players get the same answer
            ( model
            , Effect.Lamdera.sendToFrontend clientId
                (ReplayToFrontend gameId (History.replayOf (Ladder.keyOf sessionId model) gameId model.history))
            )

        FriendsToBackend ->
            ( model, Friends.sendList sessionId model )

        SearchPlayersToBackend text ->
            ( model, Effect.Lamdera.sendToFrontend clientId (PlayersFoundToFrontend text (Friends.search sessionId text model)) )

        PlayerToBackend ref ->
            ( model
            , case Friends.details sessionId ref model of
                Just details ->
                    Effect.Lamdera.sendToFrontend clientId (PlayerToFrontend details)

                Nothing ->
                    Command.none
            )

        FollowToBackend ref on ->
            Friends.follow sessionId ref on model

        InviteToBackend ref ->
            Friends.invite sessionId ref model

        DeclineInviteToBackend code ->
            Friends.decline sessionId code model

        TournamentToBackend op ->
            Tournament.handle sessionId clientId op model

        RegisterPushToBackend token language ->
            ( Push.register sessionId token language model, Command.none )

        CreateChallengeToBackend ->
            Ladder.createChallenge sessionId model

        CancelChallengeToBackend ->
            Ladder.cancelChallenge sessionId model

        AcceptChallengeToBackend code ->
            Ladder.acceptChallenge sessionId code model

        ReportPlayerToBackend ref reason ->
            Ladder.report sessionId ref reason model

        BlockPlayerToBackend ref on ->
            Ladder.block sessionId ref on model

        FeedbackToBackend feedback ->
            Feedback.receive sessionId clientId feedback model

        AdminViewToBackend ->
            Feedback.adminView sessionId clientId "" model

        AdminTrustToBackend who on ->
            Feedback.trust sessionId clientId who on model

        AdminShotToBackend id ->
            Feedback.shot sessionId clientId id model


{-| After a sign-in, the admin's account is pinned (Admins.pin) and told so. -}
pinAdmins : SessionId -> ( BackendModel, Command BackendOnly ToFrontend BackendMsg ) -> ( BackendModel, Command BackendOnly ToFrontend BackendMsg )
pinAdmins sessionId ( model, cmd ) =
    let
        pinned =
            Admins.pin model
    in
    if pinned.admins == model.admins then
        ( model, cmd )

    else
        ( pinned, Command.batch [ cmd, Effect.Lamdera.sendToFrontends sessionId (Ladder.profileMessage sessionId pinned) ] )
