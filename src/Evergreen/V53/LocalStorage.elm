module Evergreen.V53.LocalStorage exposing (..)

import Evergreen.V53.I18n
import Evergreen.V53.Theme


type alias LocalStorage =
    { language : Evergreen.V53.I18n.Language
    , userPreference : Evergreen.V53.Theme.UserPreference
    , systemMode : Evergreen.V53.Theme.Mode
    , soundEnabled : Bool
    }
