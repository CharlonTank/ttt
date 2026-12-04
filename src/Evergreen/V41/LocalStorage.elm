module Evergreen.V41.LocalStorage exposing (..)

import Evergreen.V41.I18n
import Evergreen.V41.Theme


type alias LocalStorage =
    { language : Evergreen.V41.I18n.Language
    , userPreference : Evergreen.V41.Theme.UserPreference
    , systemMode : Evergreen.V41.Theme.Mode
    , soundEnabled : Bool
    }
