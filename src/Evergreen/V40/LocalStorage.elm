module Evergreen.V40.LocalStorage exposing (..)

import Evergreen.V40.I18n
import Evergreen.V40.Theme


type alias LocalStorage =
    { language : Evergreen.V40.I18n.Language
    , userPreference : Evergreen.V40.Theme.UserPreference
    , systemMode : Evergreen.V40.Theme.Mode
    , soundEnabled : Bool
    }
