module Accounts exposing (apple, appleChecked, delete, login, logout, register, setPassword)

{-| Saved identities, as in Makhos and Tamalou: play at once as a guest, then
keep your rating with a pseudo and a password (no e-mail).

  - register: the guest profile of this device becomes the account, rating and
    games included; the pseudo is exactly the one asked for.
  - login: this device uses the account; its guest progress is dropped (the
    players it blocked and its list of games go along, `carryGuest`).
  - logout: this device becomes a new guest.
  - delete: the account is erased for good, every device signed in to it
    becomes a new guest, and the pseudo is free again.

Passwords are salted and stretched (`rounds` of SHA-256); an unknown pseudo
and a wrong password give the same answer. Five wrong passwords on a pseudo
lock it for a minute.

Accounts made before v37 signed in with an e-mail and an unsalted SHA-256:
they log in with that e-mail (or their pseudo) and the same password, and the
password is stored salted from then on.

Sign in with Apple (the iPhone app, as in Tamalou; owner 15/12/2026): the app
gets an identity token from Apple's own sheet, the relay checks it (Apple's
keys, issuer, audience app.charlon.morpion, expiry) and gives back `sub`,
Apple's stable id for this person. `appleIds` maps it to one account, and an
account holds at most one Apple id.

  - apple AppleIn: the account holding that Apple id signs this device in
    (like login); else this device's account gets it; else this guest becomes
    an account reached with Apple, its pseudo kept and no password
    (`NoPassword`: its first password needs no old one, then it signs in on
    the web and Android too). An Apple id held by an empty account (no
    password, no game) goes to the account signed in here, and the empty
    one goes away (`takeApple`). Signed in to such an empty account, one
    can also log in to another account with its password: the Apple id goes
    along, unless that account has its own.
  - apple AppleDelete: a fresh token of the account's own Apple id erases an
    account that has no password.

-}

import Crypto.Hash
import Duration
import Effect.Command as Command exposing (BackendOnly, Command)
import Effect.Http
import Effect.Lamdera exposing (SessionId)
import Effect.Time
import Env
import Friends
import History
import Json.Decode as D
import Json.Encode as E
import Ladder
import Names
import Random
import SeqDict
import Set
import Tournament
import Types exposing (..)


type alias Cmd =
    Command BackendOnly ToFrontend BackendMsg


rounds : Int
rounds =
    1500


lockAfter : Int
lockAfter =
    5


lockMs : Int
lockMs =
    60000


hash : String -> String -> String
hash salt password =
    List.foldl
        (\_ acc -> Crypto.Hash.sha256 (acc ++ salt ++ password))
        ""
        (List.range 1 rounds)


matches : String -> StoredPassword -> Bool
matches password stored =
    case stored of
        Salted salted ->
            hash salted.salt password == salted.hash

        LegacySha256 legacy ->
            Crypto.Hash.sha256 password == legacy

        NoPassword ->
            False


validPassword : String -> Bool
validPassword password =
    String.length password >= 6 && String.length password <= 72


reply : SessionId -> AccountOp -> Maybe AccountError -> Cmd
reply sessionId op error =
    Effect.Lamdera.sendToFrontends sessionId (AccountResultToFrontend op error)


sendProfile : SessionId -> BackendModel -> Cmd
sendProfile sessionId model =
    Effect.Lamdera.sendToFrontends sessionId (Ladder.profileMessage sessionId model)


busy : SessionId -> BackendModel -> Bool
busy sessionId model =
    let
        key =
            Ladder.keyOf sessionId model
    in
    Ladder.inLiveGame key model || Ladder.isQueued key model


randomHex : Int -> BackendModel -> ( String, BackendModel )
randomHex length model =
    let
        ( digits, seed ) =
            Random.step (Random.list length (Random.int 0 15)) model.seed
    in
    ( digits
        |> List.map (\d -> String.slice d (d + 1) "0123456789abcdef")
        |> String.concat
    , { model | seed = seed }
    )


lockKey : String -> String
lockKey name =
    String.toLower (Names.normalize name)


{-| By pseudo, or by e-mail for the accounts made before pseudos.
-}
findAccount : String -> BackendModel -> Maybe ( String, Account )
findAccount name model =
    let
        key =
            lockKey name
    in
    SeqDict.toList model.accounts
        |> List.filter
            (\( _, account ) ->
                String.toLower account.profile.name == key || Maybe.map String.toLower account.legacyEmail == Just key
            )
        |> List.head


isLocked : String -> BackendModel -> Bool
isLocked name model =
    case SeqDict.get (lockKey name) model.loginFailures of
        Just failures ->
            Effect.Time.posixToMillis failures.lockedUntil > Effect.Time.posixToMillis model.now

        Nothing ->
            False


recordFailure : String -> BackendModel -> BackendModel
recordFailure name model =
    let
        key =
            lockKey name

        count =
            SeqDict.get key model.loginFailures |> Maybe.map .count |> Maybe.withDefault 0 |> (+) 1

        entry =
            if count >= lockAfter then
                { count = 0, lockedUntil = Effect.Time.millisToPosix (Effect.Time.posixToMillis model.now + lockMs) }

            else
                { count = count, lockedUntil = Effect.Time.millisToPosix 0 }
    in
    { model | loginFailures = SeqDict.insert key entry model.loginFailures }


clearFailures : String -> BackendModel -> BackendModel
clearFailures name model =
    { model | loginFailures = SeqDict.remove (lockKey name) model.loginFailures }


register : SessionId -> String -> String -> BackendModel -> ( BackendModel, Cmd )
register sessionId wantedName password model0 =
    let
        model =
            Ladder.ensureGuest sessionId model0

        name =
            Names.normalize wantedName

        guest =
            SeqDict.get sessionId model.guests

        taken =
            Ladder.takenNames model
    in
    if SeqDict.member sessionId model.signedIn then
        ( model, reply sessionId OpRegister (Just AlreadySignedIn) )

    else if not (Names.isAcceptable name) then
        ( model, reply sessionId OpRegister (Just BadName) )

    else if Set.member (String.toLower name) taken then
        ( model, reply sessionId OpRegister (Just NameTaken) )

    else if not (validPassword password) then
        ( model, reply sessionId OpRegister (Just BadPassword) )

    else if busy sessionId model then
        ( model, reply sessionId OpRegister (Just Busy) )

    else
        case guest of
            Just profile ->
                let
                    ( accountId, model1 ) =
                        randomHex 24 model

                    ( salt, model2 ) =
                        randomHex 32 model1

                    account =
                        { profile = { profile | name = name }
                        , password = Salted { salt = salt, hash = hash salt password }
                        , legacyEmail = Nothing
                        , sessions = [ sessionId ]
                        }

                    model3 =
                        { model2
                            | accounts = SeqDict.insert accountId account model2.accounts
                            , signedIn = SeqDict.insert sessionId accountId model2.signedIn
                            , guests = SeqDict.remove sessionId model2.guests
                        }
                            |> carryGuest sessionId accountId
                in
                ( model3, Command.batch [ sendProfile sessionId model3, reply sessionId OpRegister Nothing ] )

            Nothing ->
                ( model, reply sessionId OpRegister (Just BadName) )


login : SessionId -> String -> String -> BackendModel -> ( BackendModel, Cmd )
login sessionId name password model =
    let
        -- Signed in to an account the Apple sheet made by mistake: its owner logs in to
        -- their real account from there, and the Apple id goes along (owner 17/12/2026)
        fromEmptyApple =
            SeqDict.get sessionId model.signedIn
                |> Maybe.andThen (\id -> SeqDict.get id model.accounts |> Maybe.map (Tuple.pair id))
                |> Maybe.andThen
                    (\( id, account ) ->
                        case appleOf id model of
                            Just sub ->
                                if isEmptyAppleAccount id account model then
                                    Just { sub = sub, id = id, account = account }

                                else
                                    Nothing

                            Nothing ->
                                Nothing
                    )
    in
    if SeqDict.member sessionId model.signedIn && fromEmptyApple == Nothing then
        ( model, reply sessionId OpLogin (Just AlreadySignedIn) )

    else if isLocked name model then
        ( model, reply sessionId OpLogin (Just Locked) )

    else
        case findAccount name model of
            Just ( accountId, account ) ->
                if not (matches password account.password) then
                    ( recordFailure name model, reply sessionId OpLogin (Just WrongCredentials) )

                else if busy sessionId model then
                    ( model, reply sessionId OpLogin (Just Busy) )

                else
                    let
                        ( password2, model1 ) =
                            case account.password of
                                LegacySha256 _ ->
                                    let
                                        ( salt, m ) =
                                            randomHex 32 model
                                    in
                                    ( Salted { salt = salt, hash = hash salt password }, m )

                                _ ->
                                    ( account.password, model )

                        model2 =
                            { model1
                                | accounts =
                                    SeqDict.insert accountId
                                        { account
                                            | sessions = sessionId :: List.filter ((/=) sessionId) account.sessions
                                            , password = password2
                                        }
                                        model1.accounts
                                , signedIn = SeqDict.insert sessionId accountId model1.signedIn
                                , guests = SeqDict.remove sessionId model1.guests
                            }
                                |> carryGuest sessionId accountId
                                |> clearFailures name
                    in
                    case fromEmptyApple of
                        Just empty ->
                            if appleOf accountId model2 == Nothing then
                                takeApple OpLogin sessionId empty.sub accountId empty.id empty.account model2

                            else
                                -- This account has its own Apple id: the empty one stays, without this device
                                let
                                    model3 =
                                        { model2
                                            | accounts =
                                                SeqDict.update empty.id
                                                    (Maybe.map (\a -> { a | sessions = List.filter ((/=) sessionId) a.sessions }))
                                                    model2.accounts
                                        }
                                in
                                ( model3, Command.batch [ sendProfile sessionId model3, reply sessionId OpLogin Nothing ] )

                        Nothing ->
                            ( model2, Command.batch [ sendProfile sessionId model2, reply sessionId OpLogin Nothing ] )

            Nothing ->
                -- Same work and same answer as a wrong password
                let
                    _ =
                        hash "unknown-pseudo" password
                in
                ( recordFailure name model, reply sessionId OpLogin (Just WrongCredentials) )


{-| What follows a guest into the account they made or signed in to: the
players they blocked and their games (History). The device's next guest, after
a logout, finds neither.
-}
carryGuest : SessionId -> String -> BackendModel -> BackendModel
carryGuest sessionId accountId model =
    { model | history = History.rekey (GuestKey sessionId) (AccountKey accountId) model.history }
        |> carryBlocks sessionId accountId
        |> Friends.carry (GuestKey sessionId) (AccountKey accountId)
        |> Tournament.carry (GuestKey sessionId) (AccountKey accountId)


{-| The players I blocked as a guest stay blocked once I sign in. -}
carryBlocks : SessionId -> String -> BackendModel -> BackendModel
carryBlocks sessionId accountId model =
    case SeqDict.get (GuestKey sessionId) model.blocks of
        Just fromGuest ->
            let
                mine =
                    SeqDict.get (AccountKey accountId) model.blocks |> Maybe.withDefault []

                added =
                    List.filter (\b -> not (List.any (\m -> m.ref == b.ref) mine)) fromGuest
            in
            { model
                | blocks =
                    model.blocks
                        |> SeqDict.remove (GuestKey sessionId)
                        |> SeqDict.insert (AccountKey accountId) (List.take 200 (added ++ mine))
            }

        Nothing ->
            model


logout : SessionId -> BackendModel -> ( BackendModel, Cmd )
logout sessionId model =
    case SeqDict.get sessionId model.signedIn of
        Just accountId ->
            if busy sessionId model then
                ( model, reply sessionId OpLogout (Just Busy) )

            else
                let
                    model1 =
                        { model
                            | signedIn = SeqDict.remove sessionId model.signedIn
                            , accounts =
                                SeqDict.update accountId
                                    (Maybe.map (\account -> { account | sessions = List.filter ((/=) sessionId) account.sessions }))
                                    model.accounts
                        }
                            |> Ladder.ensureGuest sessionId
                in
                ( model1, Command.batch [ sendProfile sessionId model1, reply sessionId OpLogout Nothing ] )

        Nothing ->
            ( model, reply sessionId OpLogout (Just NotSignedIn) )


delete : SessionId -> String -> BackendModel -> ( BackendModel, Cmd )
delete sessionId password model =
    case SeqDict.get sessionId model.signedIn |> Maybe.andThen (\id -> SeqDict.get id model.accounts |> Maybe.map (Tuple.pair id)) of
        Just ( accountId, account ) ->
            if isLocked account.profile.name model then
                ( model, reply sessionId OpDelete (Just Locked) )

            else if not (matches password account.password) then
                ( recordFailure account.profile.name model, reply sessionId OpDelete (Just WrongCredentials) )

            else
                erase sessionId accountId account model

        Nothing ->
            ( model, reply sessionId OpDelete (Just NotSignedIn) )


erase : SessionId -> String -> Account -> BackendModel -> ( BackendModel, Cmd )
erase sessionId accountId account model =
    if busy sessionId model then
        ( model, reply sessionId OpDelete (Just Busy) )

    else
        let
            devices =
                sessionId :: List.filter ((/=) sessionId) account.sessions

            model1 =
                List.foldl Ladder.ensureGuest
                    { model
                        | accounts = SeqDict.remove accountId model.accounts
                        , signedIn = SeqDict.filter (\_ id -> id /= accountId) model.signedIn
                        , blocks = SeqDict.remove (AccountKey accountId) model.blocks
                        , reports = List.filter (\r -> r.from /= AccountKey accountId) model.reports
                        , history = History.forget (AccountKey accountId) model.history
                        , appleIds = SeqDict.filter (\_ id -> id /= accountId) model.appleIds
                    }
                    devices
                    |> Friends.forget (AccountKey accountId)
                    |> Tournament.forget (AccountKey accountId)
                    |> clearFailures account.profile.name
        in
        ( model1
        , Command.batch
            (reply sessionId OpDelete Nothing
                :: List.map (\sid -> sendProfile sid model1) devices
            )
        )



{-| The relay checks Apple's token; AppleChecked brings back its `sub`. -}
apple : SessionId -> AppleOp -> String -> BackendModel -> ( BackendModel, Cmd )
apple sessionId op token model =
    let
        accountOp =
            appleAccountOp op
    in
    if Env.pushSecret == "" || token == "" || String.length token > 8000 then
        ( model, reply sessionId accountOp (Just AppleFailed) )

    else
        ( model
        , Effect.Http.request
            { method = "POST"
            , headers = [ Effect.Http.header "authorization" ("Bearer " ++ Env.pushSecret) ]
            , url = appleRelay
            , body = Effect.Http.jsonBody (E.object [ ( "token", E.string token ) ])
            , expect = Effect.Http.expectJson (AppleChecked sessionId op) (D.field "sub" D.string)
            , timeout = Just (Duration.seconds 20)
            , tracker = Nothing
            }
        )


appleRelay : String
appleRelay =
    "https://morpion-push.charlontank.workers.dev/apple"


appleAccountOp : AppleOp -> AccountOp
appleAccountOp op =
    case op of
        AppleIn ->
            OpApple

        AppleDelete ->
            OpDelete


appleOf : String -> BackendModel -> Maybe String
appleOf accountId model =
    SeqDict.toList model.appleIds
        |> List.filter (\( _, id ) -> id == accountId)
        |> List.head
        |> Maybe.map Tuple.first


appleChecked : SessionId -> AppleOp -> Result Effect.Http.Error String -> BackendModel -> ( BackendModel, Cmd )
appleChecked sessionId op result model0 =
    let
        model =
            Ladder.ensureGuest sessionId model0

        current =
            SeqDict.get sessionId model.signedIn

        holder sub =
            SeqDict.get sub model.appleIds
    in
    case ( result, op ) of
        ( Err _, _ ) ->
            ( model, reply sessionId (appleAccountOp op) (Just AppleFailed) )

        ( Ok sub, AppleDelete ) ->
            case current |> Maybe.andThen (\id -> SeqDict.get id model.accounts |> Maybe.map (Tuple.pair id)) of
                Just ( accountId, account ) ->
                    if holder sub == Just accountId then
                        erase sessionId accountId account model

                    else
                        ( model, reply sessionId OpDelete (Just OtherApple) )

                Nothing ->
                    ( model, reply sessionId OpDelete (Just NotSignedIn) )

        ( Ok sub, AppleIn ) ->
            case ( holder sub, current ) of
                ( Just accountId, Just signedInto ) ->
                    if accountId == signedInto then
                        ( model, Command.batch [ sendProfile sessionId model, reply sessionId OpApple Nothing ] )

                    else
                        case SeqDict.get accountId model.accounts of
                            Just empty ->
                                if appleOf signedInto model /= Nothing then
                                    ( model, reply sessionId OpApple (Just OtherApple) )

                                else if isEmptyAppleAccount accountId empty model then
                                    takeApple OpApple sessionId sub signedInto accountId empty model

                                else
                                    ( model, reply sessionId OpApple (Just AppleElsewhere) )

                            Nothing ->
                                appleChecked sessionId op result { model | appleIds = SeqDict.remove sub model.appleIds }

                ( Just accountId, Nothing ) ->
                    case SeqDict.get accountId model.accounts of
                        Just account ->
                            if busy sessionId model then
                                ( model, reply sessionId OpApple (Just Busy) )

                            else
                                let
                                    model1 =
                                        { model
                                            | accounts =
                                                SeqDict.insert accountId
                                                    { account | sessions = sessionId :: List.filter ((/=) sessionId) account.sessions }
                                                    model.accounts
                                            , signedIn = SeqDict.insert sessionId accountId model.signedIn
                                            , guests = SeqDict.remove sessionId model.guests
                                        }
                                            |> carryGuest sessionId accountId
                                in
                                ( model1, Command.batch [ sendProfile sessionId model1, reply sessionId OpApple Nothing ] )

                        Nothing ->
                            -- An Apple id left behind by an account gone: it is free again
                            appleChecked sessionId op result { model | appleIds = SeqDict.remove sub model.appleIds }

                ( Nothing, Just accountId ) ->
                    if appleOf accountId model /= Nothing then
                        ( model, reply sessionId OpApple (Just OtherApple) )

                    else
                        let
                            model1 =
                                { model | appleIds = SeqDict.insert sub accountId model.appleIds }
                        in
                        ( model1, Command.batch [ sendProfile sessionId model1, reply sessionId OpApple Nothing ] )

                ( Nothing, Nothing ) ->
                    case SeqDict.get sessionId model.guests of
                        Just profile ->
                            if busy sessionId model then
                                ( model, reply sessionId OpApple (Just Busy) )

                            else
                                let
                                    ( accountId, model1 ) =
                                        randomHex 24 model

                                    account =
                                        { profile = { profile | name = freeName profile.name model1 }
                                        , password = NoPassword
                                        , legacyEmail = Nothing
                                        , sessions = [ sessionId ]
                                        }

                                    model2 =
                                        { model1
                                            | accounts = SeqDict.insert accountId account model1.accounts
                                            , signedIn = SeqDict.insert sessionId accountId model1.signedIn
                                            , guests = SeqDict.remove sessionId model1.guests
                                            , appleIds = SeqDict.insert sub accountId model1.appleIds
                                        }
                                            |> carryGuest sessionId accountId
                                in
                                ( model2, Command.batch [ sendProfile sessionId model2, reply sessionId OpApple Nothing ] )

                        Nothing ->
                            ( model, reply sessionId OpApple (Just NotSignedIn) )


{-| An account the Apple sheet made by mistake: no password, no game, not
playing nor waiting. Only its Apple id reaches it, so nothing is lost when the
Apple id goes to another account (owner 17/12/2026: he tapped « Continue with
Apple » on the iPhone and got a new « chloeguerin », when he is Charlon).
-}
isEmptyAppleAccount : String -> Account -> BackendModel -> Bool
isEmptyAppleAccount accountId account model =
    (account.password == NoPassword)
        && (account.profile.games == 0)
        && not (Ladder.inLiveGame (AccountKey accountId) model)
        && not (Ladder.isQueued (AccountKey accountId) model)


{-| The account signed in here takes the Apple id of an empty account
(`isEmptyAppleAccount`), which goes away; the devices that were signed in to
it are signed in to this account, as the same person's Apple devices.
-}
takeApple : AccountOp -> SessionId -> String -> String -> String -> Account -> BackendModel -> ( BackendModel, Cmd )
takeApple op sessionId sub accountId emptyId empty model =
    let
        devices =
            List.filter ((/=) sessionId) empty.sessions

        rekey key =
            if key == AccountKey emptyId then
                AccountKey accountId

            else
                key

        model1 =
            { model
                | accounts =
                    model.accounts
                        |> SeqDict.remove emptyId
                        |> SeqDict.update accountId
                            (Maybe.map
                                (\account ->
                                    { account
                                        | sessions =
                                            account.sessions ++ List.filter (\sid -> not (List.member sid account.sessions)) devices
                                    }
                                )
                            )
                , signedIn =
                    SeqDict.map
                        (\_ id ->
                            if id == emptyId then
                                accountId

                            else
                                id
                        )
                        model.signedIn
                , blocks =
                    case SeqDict.get (AccountKey emptyId) model.blocks of
                        Just fromEmpty ->
                            let
                                mine =
                                    SeqDict.get (AccountKey accountId) model.blocks |> Maybe.withDefault []

                                added =
                                    List.filter (\b -> not (List.any (\m -> m.ref == b.ref) mine)) fromEmpty
                            in
                            model.blocks
                                |> SeqDict.remove (AccountKey emptyId)
                                |> SeqDict.insert (AccountKey accountId) (List.take 200 (added ++ mine))

                        Nothing ->
                            model.blocks
                , reports = List.map (\r -> { r | from = rekey r.from }) model.reports

                -- It can hold friendly games: they don't count in its profile
                , history = History.rekey (AccountKey emptyId) (AccountKey accountId) model.history
                , appleIds = SeqDict.insert sub accountId model.appleIds
            }
                |> Friends.carry (AccountKey emptyId) (AccountKey accountId)
                |> Tournament.carry (AccountKey emptyId) (AccountKey accountId)
                |> clearFailures empty.profile.name
    in
    ( model1
    , Command.batch
        (sendProfile sessionId model1
            :: reply sessionId op Nothing
            :: List.map (\sid -> sendProfile sid model1) devices
        )
    )


{-| The guest's pseudo, or the same with a number when an account or a bot has it. -}
freeName : String -> BackendModel -> String
freeName name model =
    let
        taken =
            Ladder.takenNames model

        free candidate =
            not (Set.member (String.toLower candidate) taken)
    in
    if free name then
        name

    else
        List.range 2 999
            |> List.map (\n -> String.left (16 - String.length (String.fromInt n)) name ++ String.fromInt n)
            |> List.filter free
            |> List.head
            |> Maybe.withDefault name


{-| The first password of an account made with Apple: no old one asked. -}
setPassword : SessionId -> String -> BackendModel -> ( BackendModel, Cmd )
setPassword sessionId password model =
    case SeqDict.get sessionId model.signedIn |> Maybe.andThen (\id -> SeqDict.get id model.accounts |> Maybe.map (Tuple.pair id)) of
        Just ( accountId, account ) ->
            if account.password /= NoPassword then
                ( model, reply sessionId OpSetPassword (Just WrongCredentials) )

            else if not (validPassword password) then
                ( model, reply sessionId OpSetPassword (Just BadPassword) )

            else
                let
                    ( salt, model1 ) =
                        randomHex 32 model

                    model2 =
                        { model1
                            | accounts =
                                SeqDict.insert accountId
                                    { account | password = Salted { salt = salt, hash = hash salt password } }
                                    model1.accounts
                        }
                in
                ( model2, Command.batch [ sendProfile sessionId model2, reply sessionId OpSetPassword Nothing ] )

        Nothing ->
            ( model, reply sessionId OpSetPassword (Just NotSignedIn) )
