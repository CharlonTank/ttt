module Evergreen.V41.Id exposing (..)

import UUID


type GameId
    = GameId Never


type Id a
    = Id UUID.UUID
