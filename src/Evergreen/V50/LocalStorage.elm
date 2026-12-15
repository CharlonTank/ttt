module Evergreen.V50.LocalStorage exposing (..)

import Evergreen.V50.I18n
import Evergreen.V50.Theme


type alias LocalStorage =
    { language : Evergreen.V50.I18n.Language
    , userPreference : Evergreen.V50.Theme.UserPreference
    , systemMode : Evergreen.V50.Theme.Mode
    , soundEnabled : Bool
    }
