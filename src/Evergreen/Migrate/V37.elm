module Evergreen.Migrate.V37 exposing (..)

{-| v37: guests, pseudo accounts, Glicko-2 ladder and bots.

The e-mail accounts of v35 are kept: each becomes a pseudo account (its old
name, made unique) that still logs in with its e-mail and password; the
password is stored salted at the first login. Sessions signed in to them stay
signed in. Live games and the old queue are dropped (the old Elo never left
the game records, so there is no rating to carry over).

-}

import Dict
import Evergreen.V35.Id
import Evergreen.V35.Types as Old
import Evergreen.V37.Rating
import Evergreen.V37.Types as New
import Lamdera.Migrations exposing (..)
import SeqDict
import Time
import UUID


frontendModel : Old.FrontendModel -> ModelMigration New.FrontendModel New.FrontendMsg
frontendModel _ =
    ModelReset


backendModel : Old.BackendModel -> ModelMigration New.BackendModel New.BackendMsg
backendModel old =
    ModelMigrated ( migrateBackend old, Cmd.none )


frontendMsg : Old.FrontendMsg -> MsgMigration New.FrontendMsg New.FrontendMsg
frontendMsg _ =
    MsgOldValueIgnored


toBackend : Old.ToBackend -> MsgMigration New.ToBackend New.BackendMsg
toBackend _ =
    MsgOldValueIgnored


backendMsg : Old.BackendMsg -> MsgMigration New.BackendMsg New.BackendMsg
backendMsg _ =
    MsgOldValueIgnored


toFrontend : Old.ToFrontend -> MsgMigration New.ToFrontend New.FrontendMsg
toFrontend _ =
    MsgOldValueIgnored


initialRating : Evergreen.V37.Rating.Rating
initialRating =
    { value = 1500, deviation = 350, volatility = 0.06 }


accountIdOf : Old.User -> String
accountIdOf user =
    case user.id of
        Evergreen.V35.Id.Id uuid ->
            "legacy-" ++ UUID.toString uuid


{-| Old names were "Player " ++ the first 5 letters of the e-mail; keep them,
cut to 16 characters, and number the duplicates.
-}
uniqueNames : List Old.User -> Dict.Dict String String
uniqueNames users =
    List.foldl
        (\user ( names, taken ) ->
            let
                base =
                    String.left 13 (String.trim user.name)

                pick n =
                    let
                        candidate =
                            if n == 0 then
                                String.left 16 (String.trim user.name)

                            else
                                base ++ String.fromInt n
                    in
                    if Dict.member (String.toLower candidate) taken then
                        pick (n + 1)

                    else
                        candidate

                name =
                    pick 0
            in
            ( Dict.insert (accountIdOf user) name names, Dict.insert (String.toLower name) () taken )
        )
        ( Dict.empty, Dict.empty )
        users
        |> Tuple.first


migrateBackend : Old.BackendModel -> New.BackendModel
migrateBackend old =
    let
        users =
            SeqDict.values old.users

        names =
            uniqueNames users

        sessionsOfEmail email =
            SeqDict.toList old.sessions
                |> List.filter (\( _, session ) -> session.email == Just email)
                |> List.map Tuple.first

        accounts =
            users
                |> List.map
                    (\user ->
                        ( accountIdOf user
                        , { profile =
                                { name = Dict.get (accountIdOf user) names |> Maybe.withDefault user.name
                                , rating = initialRating
                                , games = 0
                                , wins = 0
                                , draws = 0
                                , losses = 0
                                , lastSeen = Time.millisToPosix 0
                                }
                          , password = New.LegacySha256 user.encryptedPassword
                          , legacyEmail = Just user.email
                          , sessions = sessionsOfEmail user.email
                          }
                        )
                    )
                |> SeqDict.fromList

        signedIn =
            users
                |> List.concatMap (\user -> List.map (\sessionId -> ( sessionId, accountIdOf user )) (sessionsOfEmail user.email))
                |> SeqDict.fromList
    in
    { now = Time.millisToPosix 0
    , seed = old.seed
    , guests = SeqDict.empty
    , accounts = accounts
    , signedIn = signedIn
    , loginFailures = SeqDict.empty
    , bots = SeqDict.empty
    , queue = []
    , games = SeqDict.empty
    , finishedGames = SeqDict.empty
    , connections = SeqDict.empty
    }
