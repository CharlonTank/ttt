module Accounts exposing (delete, login, logout, register)

{-| Saved identities, as in Makhos and Tamalou: play at once as a guest, then
keep your rating with a pseudo and a password (no e-mail).

  - register: the guest profile of this device becomes the account, rating and
    games included; the pseudo is exactly the one asked for.
  - login: this device uses the account; its guest progress is dropped.
  - logout: this device becomes a new guest.
  - delete: the account is erased for good, every device signed in to it
    becomes a new guest, and the pseudo is free again.

Passwords are salted and stretched (`rounds` of SHA-256); an unknown pseudo
and a wrong password give the same answer. Five wrong passwords on a pseudo
lock it for a minute.

Accounts made before v37 signed in with an e-mail and an unsalted SHA-256:
they log in with that e-mail (or their pseudo) and the same password, and the
password is stored salted from then on.

-}

import Crypto.Hash
import Effect.Command as Command exposing (BackendOnly, Command)
import Effect.Lamdera exposing (SessionId)
import Effect.Time
import Ladder
import Names
import Random
import SeqDict
import Set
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
                            |> carryBlocks sessionId accountId
                in
                ( model3, Command.batch [ sendProfile sessionId model3, reply sessionId OpRegister Nothing ] )

            Nothing ->
                ( model, reply sessionId OpRegister (Just BadName) )


login : SessionId -> String -> String -> BackendModel -> ( BackendModel, Cmd )
login sessionId name password model =
    if SeqDict.member sessionId model.signedIn then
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

                                Salted _ ->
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
                                |> carryBlocks sessionId accountId
                                |> clearFailures name
                    in
                    ( model2, Command.batch [ sendProfile sessionId model2, reply sessionId OpLogin Nothing ] )

            Nothing ->
                -- Same work and same answer as a wrong password
                let
                    _ =
                        hash "unknown-pseudo" password
                in
                ( recordFailure name model, reply sessionId OpLogin (Just WrongCredentials) )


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

            else if busy sessionId model then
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
                            }
                            devices
                            |> clearFailures account.profile.name
                in
                ( model1
                , Command.batch
                    (reply sessionId OpDelete Nothing
                        :: List.map (\sid -> sendProfile sid model1) devices
                    )
                )

        Nothing ->
            ( model, reply sessionId OpDelete (Just NotSignedIn) )
