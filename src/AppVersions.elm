module AppVersions exposing (installPage, updateFor)

{-| When the installed iPhone or Android app is older than the newest one
people can get, the game opens a full-screen window "New update" whose button
leads to it (Charles, 15/12/2026, for all his apps: "dès que l'app est à mettre
à jour […] une pop-up qui doit s'afficher en plein écran, qu'on peut quitter
[…] avec un gros bouton mise à jour").

The game itself is this website, always the newest; only the native shell
(capacitor/) needs a new install. So these numbers change only when a new
native build is really out, each for its channel:

  - `iosAdhoc`: the build on the install page for friends (push/, /install),
    raised once scripts/adhoc.py has put it there;
  - `iosStore`: the build Apple has on sale (raise it when the App Store has it,
    not when it's sent for review);
  - `android`: the versionCode Google Play gives the testers.

-}

import Types exposing (NativeApp)


latest : { iosAdhoc : Int, iosStore : Int, android : Int }
latest =
    { iosAdhoc = 4
    , iosStore = 0
    , android = 0
    }


{-| Where friends install the iPhone app without the App Store. -}
installPage : String
installPage =
    "https://morpion-push.charlontank.workers.dev/install"


appStore : String
appStore =
    "https://apps.apple.com/app/id6843412363"


googlePlay : String
googlePlay =
    "https://play.google.com/store/apps/details?id=app.charlon.morpion"


{-| The page to open when this app is out of date; Nothing when it's the newest
(or when it couldn't tell its build, 0).
-}
updateFor : String -> NativeApp -> Maybe String
updateFor platform app =
    let
        older newest url =
            if app.build > 0 && app.build < newest then
                Just url

            else
                Nothing
    in
    case ( platform, app.channel ) of
        ( "ios", "adhoc" ) ->
            older latest.iosAdhoc installPage

        ( "ios", _ ) ->
            older latest.iosStore appStore

        ( "android", _ ) ->
            older latest.android googlePlay

        _ ->
            Nothing
