module Evergreen.V37.LocalStorage exposing (..)

import Evergreen.V37.I18n
import Evergreen.V37.Theme


type alias LocalStorage =
    { language : Evergreen.V37.I18n.Language
    , userPreference : Evergreen.V37.Theme.UserPreference
    , systemMode : Evergreen.V37.Theme.Mode
    , soundEnabled : Bool
    }
