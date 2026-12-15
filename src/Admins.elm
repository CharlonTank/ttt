module Admins exposing (isAdmin, isAdminAccount, pin)

{-| Who may open the admin page (the feedbacks, the trusted list), as in Tamalou
where the admins are player ids (ADMIN_PIDS): here account ids, kept in
`BackendModel.admins`.

Charles (15/12/2026): "il faut toujours qu'il y ait des admins sur le système.
Pour l'instant, le seul admin, c'est moi, charles.assus@gmail.com et
hartosquatique@gmail.com", then "Fais comme dans @Tamalou". Accounts have no
e-mail since v37 (a pseudo and a password), so:

  - the account named "Charlon" (his name in Tamalou) is pinned as admin the
    first time it signs in or registers, by its id: renaming it keeps the
    right, and another account later named "Charlon" does not get it;
  - an account made before v37 with one of his e-mails is admin too.

-}

import Effect.Lamdera exposing (SessionId)
import SeqDict
import Types exposing (..)


adminNames : List String
adminNames =
    [ "charlon" ]


adminEmails : List String
adminEmails =
    [ "charles.assus@gmail.com", "hartosquatique@gmail.com" ]


isAdminAccount : String -> BackendModel -> Bool
isAdminAccount accountId model =
    List.member accountId model.admins
        || (case SeqDict.get accountId model.accounts |> Maybe.andThen .legacyEmail of
                Just email ->
                    List.member (String.toLower (String.trim email)) adminEmails

                Nothing ->
                    False
           )


isAdmin : SessionId -> BackendModel -> Bool
isAdmin sessionId model =
    case SeqDict.get sessionId model.signedIn of
        Just accountId ->
            isAdminAccount accountId model

        Nothing ->
            False


{-| Until an admin is pinned, the account named in `adminNames` becomes one. -}
pin : BackendModel -> BackendModel
pin model =
    if List.isEmpty model.admins then
        case
            SeqDict.toList model.accounts
                |> List.filter (\( _, account ) -> List.member (String.toLower account.profile.name) adminNames)
                |> List.map Tuple.first
        of
            [] ->
                model

            ids ->
                { model | admins = ids }

    else
        model
