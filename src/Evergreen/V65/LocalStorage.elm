module Evergreen.V65.LocalStorage exposing (..)

import Evergreen.V65.I18n
import Evergreen.V65.Theme


type alias LocalStorage =
    { language : Evergreen.V65.I18n.Language
    , userPreference : Evergreen.V65.Theme.UserPreference
    , systemMode : Evergreen.V65.Theme.Mode
    , soundEnabled : Bool
    }
