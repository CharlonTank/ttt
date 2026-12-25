module Evergreen.V63.LocalStorage exposing (..)

import Evergreen.V63.I18n
import Evergreen.V63.Theme


type alias LocalStorage =
    { language : Evergreen.V63.I18n.Language
    , userPreference : Evergreen.V63.Theme.UserPreference
    , systemMode : Evergreen.V63.Theme.Mode
    , soundEnabled : Bool
    }
