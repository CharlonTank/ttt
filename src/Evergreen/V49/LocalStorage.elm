module Evergreen.V49.LocalStorage exposing (..)

import Evergreen.V49.I18n
import Evergreen.V49.Theme


type alias LocalStorage =
    { language : Evergreen.V49.I18n.Language
    , userPreference : Evergreen.V49.Theme.UserPreference
    , systemMode : Evergreen.V49.Theme.Mode
    , soundEnabled : Bool
    }
