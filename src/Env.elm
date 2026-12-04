module Env exposing (..)

-- The Env.elm file is for per-environment configuration.
-- See https://dashboard.lamdera.app/docs/environment for more info.


dummyConfigItem =
    ""


{-| The notification relay's shared secret (push/, PUSH_SECRET). Empty here and
in `lamdera live`: nothing is sent. Production: dashboard > Config.
-}
pushSecret : String
pushSecret =
    ""
