port module Ports exposing (scrollRow, storeToken, tokenStored, videoCommand, videoEnded, videoStatus)


port scrollRow : { rowId : String, delta : Float } -> Cmd msg


{-| Commands sent down to the JS side to drive the real `<video>` element
(Elm has no built-in media-element bindings). `action` is one of "play",
"pause", "seek", "skip", "mute", "volume", "fullscreen"; `value` carries
the seek target / skip delta / volume level and is ignored otherwise.
-}
port videoCommand : { action : String, value : Float } -> Cmd msg


{-| Status pushed up from the JS side on every timeupdate/play/pause/
volumechange event of the real `<video>` element.
-}
port videoStatus : ({ currentTime : Float, duration : Float, paused : Bool, muted : Bool, volume : Float } -> msg) -> Sub msg


{-| Item id of the real `<video>` element that fired a native `ended` event. -}
port videoEnded : (String -> msg) -> Sub msg


{-| Token dropped (sign-out / stale session). m111 (CWE-922): the token is
no longer persisted in localStorage -- the JS subscriber only removes any
legacy stored copy; the HttpOnly fms_session cookie carries the session. -}
port storeToken : String -> Cmd msg


{-| Startup ping from JS (always the empty string since m111: nothing is
read from localStorage any more). Elm answers it by probing the session
user through the HttpOnly fms_session cookie (GET /Users/Me with no header
token) so the login survives reloads without script-readable storage. -}
port tokenStored : (String -> msg) -> Sub msg
