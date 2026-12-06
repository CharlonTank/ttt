module Evergreen.V48.LocalStorage exposing (..)

import Evergreen.V48.I18n
import Evergreen.V48.Theme


type alias LocalStorage =
    { language : Evergreen.V48.I18n.Language
    , userPreference : Evergreen.V48.Theme.UserPreference
    , systemMode : Evergreen.V48.Theme.Mode
    , soundEnabled : Bool
    }
