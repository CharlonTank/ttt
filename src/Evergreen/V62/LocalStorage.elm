module Evergreen.V62.LocalStorage exposing (..)

import Evergreen.V62.I18n
import Evergreen.V62.Theme


type alias LocalStorage =
    { language : Evergreen.V62.I18n.Language
    , userPreference : Evergreen.V62.Theme.UserPreference
    , systemMode : Evergreen.V62.Theme.Mode
    , soundEnabled : Bool
    }
