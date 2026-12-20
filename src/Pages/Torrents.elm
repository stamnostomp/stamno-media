module Pages.Torrents exposing (view)

{-| Phase 6: torrent management UI. Lists the torrents returned by
GET /Torrents with live progress/speed/peers/ETA, per-torrent
pause/resume/reannounce/remove controls, a magnet input for adding new
torrents, a connection status indicator from GET /Torrents/Status, and an
auto-refresh handled from the shared Tick in Update.elm. -}

import Api
import Components exposing (formatBytes)
import Html exposing (Html, button, div, input, span, text)
import Html.Attributes exposing (class, disabled, placeholder, style, value)
import Html.Events exposing (onClick, onInput)
import Types exposing (Model, Msg(..))


view : Model -> Html Msg
view model =
    div [ class "pa4" ]
        [ div [ class "flex flex-wrap items-center justify-between gap-3 mb4" ]
            [ div [ class "text-xl ttu tracked-wide fg-primary" ] [ text "Torrents" ]
            , viewConnectionStatus model.torrentStatus
            ]
        , viewAddMagnet model
        , viewNotice model.torrentNotice
        , case model.torrentsError of
            Just err ->
                div [ class "f7 pa2 mb2 ba b--strong fg-primary" ]
                    [ text ("Downloader unreachable: " ++ err ++ " - statuses may be stale.") ]

            Nothing ->
                text ""
        , if List.isEmpty model.torrents then
            div [ class "f7 fg-muted ttu tracked-wide pa3 bt b--default" ] [ text "NO TORRENTS" ]

          else
            div [ class "flex flex-column bt b--default" ]
                (List.map (viewTorrent model) model.torrents)
        ]


viewConnectionStatus : Maybe Api.TorrentConnectionStatus -> Html Msg
viewConnectionStatus mStatus =
    case mStatus of
        Nothing ->
            statusTag "CLIENT: CONNECTING..." "b--default b--dashed fg-muted"

        Just status ->
            if status.ok && status.connected then
                div [ class "flex flex-wrap items-center gap-2" ]
                    [ statusTag "CLIENT: CONNECTED" "b--strong fg-primary"
                    , case status.version of
                        Just v ->
                            span [ class "f7 fg-muted tracked-wide" ] [ text ("v" ++ v) ]

                        Nothing ->
                            text ""
                    ]

            else
                div [ class "flex flex-wrap items-center gap-2" ]
                    [ statusTag "CLIENT: OFFLINE" "b--default b--dashed fg-muted"
                    , case status.error of
                        Just e ->
                            span [ class "f7 fg-muted tracked-wide" ] [ text (String.toUpper e) ]

                        Nothing ->
                            text ""
                    ]


statusTag : String -> String -> Html Msg
statusTag label tone =
    div
        [ class "ba f7 tracked-wide ttu"
        , class tone
        , style "padding" "4px 12px"
        ]
        [ text label ]


viewAddMagnet : Model -> Html Msg
viewAddMagnet model =
    div
        [ class "flex flex-wrap items-center gap-3 mb3" ]
        [ input
            [ class "flex-auto f6 tracked-wide"
            , style "min-width" "240px"
            , style "padding" "8px 12px"
            , placeholder "PASTE MAGNET LINK"
            , value model.torrentMagnet
            , onInput SetTorrentMagnet
            ]
            []
        , button
            [ class "btn btn-primary"
            , disabled (model.torrentAdding || String.isEmpty (String.trim model.torrentMagnet))
            , onClick AddTorrentMagnet
            ]
            [ text
                (if model.torrentAdding then
                    "Adding..."

                 else
                    "Add Magnet"
                )
            ]
        ]


viewNotice : Maybe String -> Html Msg
viewNotice mNotice =
    case mNotice of
        Nothing ->
            text ""

        Just notice ->
            div [ class "ba b--default bg-panel pa2 mb4 f7 ttu tracked-wide fg-muted flex items-center justify-between" ]
                [ text notice
                , div [ class "pointer fg-secondary pl4", onClick ClearTorrentNotice ] [ text "X" ]
                ]


viewTorrent : Model -> Api.TorrentInfo -> Html Msg
viewTorrent model t =
    let
        busy =
            model.torrentActionId /= Nothing
    in
    div [ class "req-row flex flex-wrap items-center gap-4 pv3 ph2 bb b--default" ]
        [ div [ class "flex-auto flex flex-column gap-2", style "min-width" "220px" ]
            [ div [ class "flex flex-wrap items-center gap-2" ]
                [ div [ class "f5 ttu tracked-wide fg-primary" ] [ text (if String.isEmpty t.name then t.id else t.name) ]
                , stateBadge t.state
                ]
            , progressBar t.progress
            , div [ class "f7 fg-muted" ] [ text (torrentMeta t) ]
            ]
        , div [ class "flex flex-wrap items-center gap-2" ]
            [ if isPaused t.state then
                actionButton busy "Resume" (ResumeTorrent t.id)

              else
                actionButton busy "Pause" (PauseTorrent t.id)
            , actionButton busy "Reannounce" (ReannounceTorrent t.id)
            , removeButton busy "Remove" (RemoveTorrent t.id False)
            , removeButton busy "Remove+Data" (RemoveTorrent t.id True)
            ]
        ]


actionButton : Bool -> String -> Msg -> Html Msg
actionButton busy label msg =
    button
        [ class "req-btn f7 tracked-wide ttu pointer"
        , style "padding" "6px 12px"
        , style "background" "transparent"
        , style "font-family" "inherit"
        , style "color" "inherit"
        , disabled busy
        , onClick msg
        ]
        [ text label ]


removeButton : Bool -> String -> Msg -> Html Msg
removeButton busy label msg =
    button
        [ class "req-btn f7 tracked-wide ttu pointer"
        , style "padding" "6px 12px"
        , style "background" "transparent"
        , style "font-family" "inherit"
        , style "color" "inherit"
        , style "border-style" "dashed"
        , disabled busy
        , onClick msg
        ]
        [ text label ]


progressBar : Float -> Html Msg
progressBar progress =
    let
        pct =
            clamp 0 100 progress
    in
    div [ class "flex items-center gap-2" ]
        [ div
            [ class "ba b--default flex-none"
            , style "width" "160px"
            , style "max-width" "100%"
            , style "height" "6px"
            ]
            [ div
                [ class "bg-white h-100"
                , style "width" (String.fromFloat pct ++ "%")
                ]
                []
            ]
        , div [ class "f7 fg-muted ttu tracked-wide" ]
            [ text (String.fromInt (round pct) ++ "%") ]
        ]


stateBadge : String -> Html Msg
stateBadge state =
    let
        lower =
            String.toLower state

        tone =
            if String.contains "seed" lower then
                "b--strong fg-primary bg-panel"

            else if String.contains "download" lower then
                "b--default fg-primary bg-panel"

            else if String.contains "pause" lower then
                "b--default b--dashed fg-muted"

            else if String.contains "error" lower then
                "b--strong fg-muted"

            else if String.contains "check" lower || String.contains "queued" lower then
                "b--default b--dashed fg-secondary"

            else
                "b--default fg-secondary"

        label =
            if String.isEmpty (String.trim state) then
                "UNKNOWN"

            else
                String.toUpper state
    in
    div
        [ class "ba f7 tracked-wide ttu"
        , class tone
        , style "padding" "2px 8px"
        ]
        [ text label ]


isPaused : String -> Bool
isPaused state =
    String.contains "pause" (String.toLower state)


torrentMeta : Api.TorrentInfo -> String
torrentMeta t =
    String.join " · "
        (List.filter (not << String.isEmpty)
            [ "DL " ++ formatRate t.downloadRate
            , "UL " ++ formatRate t.uploadRate
            , "SEEDS " ++ String.fromInt t.seeds
            , "PEERS " ++ String.fromInt t.peers
            , "ETA " ++ formatEta t.eta t.state
            , "SIZE " ++ formatBytes (round t.totalSize)
            , "RATIO " ++ formatRatio t.ratio
            ]
        )


formatRate : Float -> String
formatRate rate =
    if rate <= 0 then
        "0 KB/s"

    else if rate >= 1048576 then
        String.fromFloat (roundTo1 (rate / 1048576)) ++ " MB/s"

    else if rate >= 1024 then
        String.fromFloat (roundTo1 (rate / 1024)) ++ " KB/s"

    else
        String.fromInt (round rate) ++ " B/s"


formatRatio : Float -> String
formatRatio ratio =
    if ratio <= 0 then
        "-"

    else
        String.fromFloat (roundTo1 ratio)


formatEta : Float -> String -> String
formatEta eta state =
    let
        lower =
            String.toLower state

        active =
            String.contains "download" lower
                || String.contains "seed" lower
                || String.contains "check" lower
    in
    if not active || eta <= 0 then
        "-"

    else if eta >= 8640000 || eta >= 4294967000 then
        "\u{221E}"

    else
        let
            total =
                round eta

            h =
                total // 3600

            m =
                modBy 60 (total // 60)

            s =
                modBy 60 total
        in
        if h > 0 then
            String.fromInt h ++ "h " ++ pad2 m ++ "m"

        else if m > 0 then
            String.fromInt m ++ "m " ++ pad2 s ++ "s"

        else
            String.fromInt s ++ "s"


pad2 : Int -> String
pad2 n =
    if n < 10 then
        "0" ++ String.fromInt n

    else
        String.fromInt n


roundTo1 : Float -> Float
roundTo1 x =
    toFloat (round (x * 10)) / 10
