module Evergreen.V64.LocalStorage exposing (..)

import Evergreen.V64.I18n
import Evergreen.V64.Theme


type alias LocalStorage =
    { language : Evergreen.V64.I18n.Language
    , userPreference : Evergreen.V64.Theme.UserPreference
    , systemMode : Evergreen.V64.Theme.Mode
    , soundEnabled : Bool
    }
