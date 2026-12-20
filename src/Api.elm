module Api exposing
    ( AuthResult
    , baseUrl
    , ContinueItem
    , CreateRequestPayload
    , DiscoverItem
    , Item
    , ItemMetadata
    , PlaybackInfo
    , Release
    , RequestEntry
    , SearchResults
    , SeriesDetail
    , SeriesEpisode
    , SeriesHit
    , SeriesSeason
    , Tracker
    , discoverItemDecoder
    , encodeCreateRequest
    , qParams
    , releaseDecoder
    , searchResultsDecoder
    , seriesDetailDecoder
    , seriesHitDecoder
    , authHeader
    , createRequest
    , fetchAuth
    , fetchMe
    , MeResult
    , fetchContinueWatching
    , fetchDiscoverPopular
    , fetchDiscoverSearch
    , fetchLibrary
    , fetchItemMetadata
    , fetchNew
    , fetchPlaybackInfo
    , playbackDurationSeconds
    , fetchPopular
    , fetchRequests
    , RequestsPage
    , logout
    , fetchSeriesEpisodes
    , fetchSeriesSearch
    , fetchTrackers
    , imageUrl
    , itemMetadataDecoder
    , searchIndexers
    , searchIndexersTv
    , SubtitleEntry
    , fetchIntro
    , fetchSubtitles
    , subtitleUrl
    , searchReleases
    , streamUrl
    , streamUrlVersion
    , transcodingSrc
    , episodeLabel

    , RemoteSearchResult
    , remoteSearchDecoder
    , fetchRemoteSearch
    , setItemTmdb
    , itemDecoder

    , TorrentInfo
    , TorrentConnectionStatus
    , TorrentsPage
    , fetchTorrents
    , fetchTorrentStatus
    , addTorrentMagnet
    , addTorrentUrl
    , pauseTorrent
    , resumeTorrent
    , reannounceTorrent
    , removeTorrent
    )

{-| Client for the functonal-media-server HTTP API. Progress reporting
(POST /progress) is done directly from JS in index.html on a timer, not
through Elm, so there's no Elm-side function for it. -}

import Char
import Dict
import Http
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Url


{-| API base: RELATIVE ("") so every request goes to whatever origin the
page was served from (m69) -- http://localhost:8080 on this machine, but
also http://192.168.1.95:8080 from a laptop on the LAN. -}
baseUrl : String
baseUrl =
    ""


type alias Item =
    { id : String
    , title : String
    , size : Int
    , mime : String
    , displayTitle : String
    , itemType : String
    , seriesName : Maybe String
    , itemSeason : Maybe Int
    , itemEpisode : Maybe Int
    , genres : List String
    , path : String
    , versions : List String
    }



{-| m40: optional displayTitle (server sends the TMDB title); falls back
to the raw file/release name in `title`. Accepts PascalCase too. -}
displayTitleField : Decoder (Maybe String)
displayTitleField =
    Decode.maybe
        (Decode.oneOf
            [ Decode.field "displayTitle" Decode.string
            , Decode.field "DisplayTitle" Decode.string
            ]
        )


{-| m43: item type ("movie"/"episode"/...) from lowercase `type` or
PascalCase `Type`, defaulting to "movie". -}
itemTypeField : Decoder String
itemTypeField =
    Decode.map (Maybe.withDefault "movie")
        (Decode.maybe
            (Decode.oneOf
                [ Decode.field "type" Decode.string
                , Decode.field "Type" Decode.string
                ]
            )
        )


{-| m43: optional series name for episodes. -}
seriesNameField : Decoder (Maybe String)
seriesNameField =
    Decode.maybe
        (Decode.oneOf
            [ Decode.field "seriesName" Decode.string
            , Decode.field "SeriesName" Decode.string
            ]
        )



{-| m47: season/episode numbers on legacy rows (lowercase) and Jellyfin
items (PascalCase). -}
itemSeasonField : Decoder (Maybe Int)
itemSeasonField =
    Decode.maybe
        (Decode.oneOf
            [ Decode.field "seasonNumber" Decode.int
            , Decode.field "SeasonNumber" Decode.int
            ]
        )


itemEpisodeField : Decoder (Maybe Int)
itemEpisodeField =
    Decode.maybe
        (Decode.oneOf
            [ Decode.field "episodeNumber" Decode.int
            , Decode.field "EpisodeNumber" Decode.int
            ]
        )


{-| m53b: genre list from legacy rows (lowercase `genres`) or Jellyfin
items (PascalCase `Genres`), default []. -}
itemGenresField : Decoder (List String)
itemGenresField =
    Decode.map (Maybe.withDefault [])
        (Decode.maybe
            (Decode.oneOf
                [ Decode.field "genres" (Decode.list Decode.string)
                , Decode.field "Genres" (Decode.list Decode.string)
                ]
            )
        )


{-| m106: item versions list from lowercase `versions` or PascalCase `Versions`,
default []. -}
itemVersionsField : Decoder (List String)
itemVersionsField =
    Decode.map (Maybe.withDefault [])
        (Decode.maybe
            (Decode.oneOf
                [ Decode.field "versions" (Decode.list Decode.string)
                , Decode.field "Versions" (Decode.list Decode.string)
                ]
            )
        )


{-| 7-field constructor; itemSeason/itemEpisode are layered on by map2
(the pinned elm/json has no map9+). m106: added versions parameter. -}
mkItem : String -> String -> Int -> String -> String -> String -> Maybe String -> List String -> Item
mkItem id title size mime displayTitle itemType seriesName versions =
    Item id title size mime displayTitle itemType seriesName Nothing Nothing [] "" versions


{-| m77: optional file path (lowercase `path` from /library, PascalCase
`Path` from /Items), default "". -}
pathField : Decoder String
pathField =
    Decode.map (Maybe.withDefault "")
        (Decode.maybe
            (Decode.oneOf
                [ Decode.field "path" Decode.string
                , Decode.field "Path" Decode.string
                ]
            )
        )


itemDecoder : Decoder Item
itemDecoder =
    Decode.map2 (\i p -> { i | path = p })
        (Decode.map2 (\i vs -> { i | versions = vs })
            (Decode.map2 (\i md -> { i | displayTitle = Maybe.withDefault i.title md })
                (Decode.map2 (\i gs -> { i | genres = gs })
                    (Decode.map2 (\i se -> { i | itemSeason = se })
                        (Decode.map2 (\i ep -> { i | itemEpisode = ep })
                            (Decode.map8 mkItem
                            (Decode.field "id" Decode.string)
                            (Decode.field "title" Decode.string)
                            (Decode.field "size" Decode.int)
                            (Decode.field "mime" Decode.string)
                            (Decode.succeed "")
                                itemTypeField
                                seriesNameField
                                itemVersionsField
                            )
                            itemEpisodeField
                        )
                        itemSeasonField
                    )
                    itemGenresField
                )
                displayTitleField
            )
            itemVersionsField
        )
        pathField


{-| m81: card label for an episode item: "S01E05 · Animal Control" derived
-- from seasonNumber/episodeNumber plus the text after the SxxEyy token in
-- the file title. Nothing for non-episodes (caller falls back to
-- displayTitle), so every episode of a show no longer renders as its own
-- show card with the series name. -}
episodeLabel : Item -> Maybe String


episodeLabel i =
    case ( i.itemSeason, i.itemEpisode ) of
        ( Just s, Just e ) ->
            let
                tok =
                    "S" ++ pad2 s ++ "E" ++ pad2 e

                lt =
                    String.toLower i.title

                ltok =
                    String.toLower tok
            in
            case List.head (String.indexes ltok lt) of
                Just ix ->
                    let
                        after =
                            String.slice (ix + String.length ltok) (String.length i.title) i.title

                        cleaned =
                            cleanEpisodeName after
                    in
                    Just (tok ++ (if String.isEmpty cleaned then "" else " · " ++ cleaned))

                Nothing ->
                    Just tok

        _ ->
            Nothing


pad2 : Int -> String
pad2 n =
    String.padLeft 2 '0' (String.fromInt n)


{-| Strip leading separator junk (" - ", "–", ...) after the SxxEyy token
and a trailing release-info paren group (" (1080p ...)") from the episode
name. -}
dropSepWhile : String -> String
dropSepWhile s =
    case String.uncons s of
        Just ( c, rest ) ->
            if c == '-' || c == '–' || c == '—' || c == '·' || c == ' ' then
                dropSepWhile rest

            else
                s

        Nothing ->
            s


cleanEpisodeName : String -> String
cleanEpisodeName after =
    let
        t1 =
            String.trim after

        t3 =
            String.trim (dropSepWhile t1)
    in
    case String.indexes " (" t3 of
        first :: _ ->
            let
                tail =
                    String.slice (first + 2) (String.length t3) t3
            in
            case String.uncons tail of
                Just ( c, _ ) ->
                    if Char.isDigit c then
                        String.trim (String.slice 0 first t3)

                    else
                        t3

                Nothing ->
                    t3

        [] ->
            t3


{-| A library item with an in-progress watch percentage (0..100), as
returned by `/continuewatching`. -}
type alias ContinueItem =
    { id : String
    , title : String
    , size : Int
    , mime : String
    , progress : Int
    , displayTitle : String
    , itemType : String
    , seriesName : Maybe String
    , itemSeason : Maybe Int
    , itemEpisode : Maybe Int
    , path : String
    }


mkContinueItem : String -> String -> Int -> String -> Int -> String -> String -> Maybe String -> ContinueItem
mkContinueItem id title size mime progress displayTitle itemType seriesName =
    ContinueItem id title size mime progress displayTitle itemType seriesName Nothing Nothing ""


continueItemDecoder : Decoder ContinueItem
continueItemDecoder =
    Decode.map2 (\i p -> { i | path = p })
        (Decode.map2 (\i md -> { i | displayTitle = Maybe.withDefault i.title md })
            (Decode.map2 (\i se -> { i | itemSeason = se })
                (Decode.map2 (\i ep -> { i | itemEpisode = ep })
                    (Decode.map8 mkContinueItem
                        (Decode.field "id" Decode.string)
                        (Decode.field "title" Decode.string)
                        (Decode.field "size" Decode.int)
                        (Decode.field "mime" Decode.string)
                        (Decode.field "progress" Decode.int)
                        (Decode.succeed "")
                        itemTypeField
                        seriesNameField
                    )
                    itemEpisodeField
                )
                itemSeasonField
            )
            displayTitleField
        )
        pathField


{-| The auth token returned by POST /Users/AuthenticateByName, plus the
logged-in user's name and admin flag (from the `User` object). -}
type alias AuthResult =
    { token : String
    , userName : String
    , isAdmin : Bool
    }


{-| m87: GET /Users/Me - the user behind the current token (for restoring
the admin flag after a page reload with a stored token). -}
type alias MeResult =
    { userName : String
    , isAdmin : Bool
    }


meDecoder : Decoder MeResult
meDecoder =
    Decode.map2 MeResult
        (Decode.oneOf
            [ Decode.field "Name" Decode.string
            , Decode.field "name" Decode.string
            ]
        )
        (Decode.oneOf
            [ Decode.field "IsAdministrator" Decode.bool
            , Decode.field "isAdministrator" Decode.bool
            ]
        )


fetchMe : Maybe String -> (Result Http.Error MeResult -> msg) -> Cmd msg
fetchMe token toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/Users/Me"
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg meDecoder
        , timeout = Nothing
        , tracker = Nothing
        }


authResultDecoder : Decoder AuthResult
authResultDecoder =
    Decode.map3 AuthResult
        (Decode.field "AccessToken" Decode.string)
        (Decode.oneOf
            [ Decode.field "User" (Decode.field "Name" Decode.string)
            , Decode.field "User" (Decode.field "name" Decode.string)
            ]
        )
        (Decode.oneOf
            [ Decode.field "User" (Decode.field "IsAdministrator" Decode.bool)
            , Decode.field "User" (Decode.field "isAdministrator" Decode.bool)
            ]
        )


{-| Header sent on every authenticated request (Jellyfin/Emby style).
`Nothing` (open mode / logged out) sends no header.
-}
authHeader : Maybe String -> List Http.Header
authHeader token =
    case token of
        Just t ->
            [ Http.header "X-Emby-Token" t ]

        Nothing ->
            []


fetchAuth : String -> String -> (Result Http.Error AuthResult -> msg) -> Cmd msg
fetchAuth user pass toMsg =
    Http.post
        { url = baseUrl ++ "/Users/AuthenticateByName"
        , body =
            Http.jsonBody
                (Encode.object
                    [ ( "Username", Encode.string user )
                    , ( "Pw", Encode.string pass )
                    ]
                )
        , expect = Http.expectJson toMsg authResultDecoder
        }


fetchLibrary : Maybe String -> (Result Http.Error (List Item) -> msg) -> Cmd msg
fetchLibrary token toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/library"
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg (Decode.list itemDecoder)
        , timeout = Nothing
        , tracker = Nothing
        }


fetchContinueWatching : Maybe String -> (Result Http.Error (List ContinueItem) -> msg) -> Cmd msg
fetchContinueWatching token toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/continuewatching"
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg (Decode.list continueItemDecoder)
        , timeout = Nothing
        , tracker = Nothing
        }


fetchPopular : Maybe String -> (Result Http.Error (List Item) -> msg) -> Cmd msg
fetchPopular token toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/popular"
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg (Decode.list itemDecoder)
        , timeout = Nothing
        , tracker = Nothing
        }


fetchNew : Maybe String -> (Result Http.Error (List Item) -> msg) -> Cmd msg
fetchNew token toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/new"
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg (Decode.list itemDecoder)
        , timeout = Nothing
        , tracker = Nothing
        }


{-| m34/m89: artwork URL for an item: /Items/:id/Images/<kind>. The session
cookie (fms_session, set at login) authenticates <img> requests - the token
no longer goes into the URL (it leaked into history/logs via api_key=). -}
imageUrl : Maybe String -> String -> String -> String
imageUrl token id kind =
    baseUrl
        ++ "/Items/"
        ++ id
        ++ "/Images/"
        ++ kind
        ++ tokenQuery token


{-| m34: the TMDB metadata object stored server-side
(GET /Items/:id/metadata -> {"Metadata": {...}}; lowercase keys).
All fields optional so partial/legacy metadata still decodes. -}
type alias ItemMetadata =
    { title : Maybe String
    , overview : Maybe String
    , year : Maybe Int
    , rating : Maybe Float
    , genres : List String
    }


emptyItemMetadata : ItemMetadata
emptyItemMetadata =
    ItemMetadata Nothing Nothing Nothing Nothing []


itemMetadataDecoder : Decoder ItemMetadata
itemMetadataDecoder =
    Decode.map5 ItemMetadata
        (Decode.maybe (Decode.field "title" Decode.string))
        (Decode.maybe (Decode.field "overview" Decode.string))
        (Decode.maybe (Decode.field "year" Decode.int))
        (Decode.maybe (Decode.field "rating" Decode.float))
        (Decode.field "genres" (Decode.list Decode.string) |> Decode.maybe |> Decode.map (Maybe.withDefault []))


{-| m34: GET /Items/:id/metadata -> the Metadata object (null -> empty). -}
fetchItemMetadata : Maybe String -> String -> (Result Http.Error ItemMetadata -> msg) -> Cmd msg
fetchItemMetadata token itemId toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/Items/" ++ itemId ++ "/metadata"
        , body = Http.emptyBody
        , expect =
            Http.expectJson toMsg
                (Decode.map (Maybe.withDefault emptyItemMetadata)
                    (Decode.maybe (Decode.field "Metadata" itemMetadataDecoder))
                )
        , timeout = Nothing
        , tracker = Nothing
        }


{-| m83: one TMDB remote-search hit (GET /Items/RemoteSearch). -}
type alias RemoteSearchResult =
    { id : String
    , name : String
    , typeName : String
    , year : Maybe Int
    , tmdbId : Int
    , overview : Maybe String
    }


remoteSearchDecoder : Decoder RemoteSearchResult
remoteSearchDecoder =
    Decode.map6 RemoteSearchResult
        (Decode.field "Id" Decode.string)
        (Decode.field "Name" Decode.string)
        (Decode.field "Type" Decode.string)
        (Decode.maybe (Decode.field "ProductionYear" Decode.int))
        (Decode.field "ProviderIds" (Decode.field "Tmdb" Decode.int))
        (Decode.maybe (Decode.field "Overview" Decode.string))


{-| m83: GET /Items/RemoteSearch?searchTerm=q&type=movie|tv -}
fetchRemoteSearch : Maybe String -> String -> String -> (Result Http.Error (List RemoteSearchResult) -> msg) -> Cmd msg
fetchRemoteSearch token q type_ toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/Items/RemoteSearch?searchTerm=" ++ Url.percentEncode q ++ "&type=" ++ type_
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg (Decode.list remoteSearchDecoder)
        , timeout = Nothing
        , tracker = Nothing
        }


{-| m83: POST /items/<id>/metadata/tmdb {"TmdbId": n, "Type": "movie"|"tv"} -
admin manual TMDB override; answers the stored metadata JSON. -}
setItemTmdb : Maybe String -> String -> Int -> String -> (Result Http.Error ItemMetadata -> msg) -> Cmd msg
setItemTmdb token itemId tmdbId type_ toMsg =
    Http.request
        { method = "POST"
        , headers = authHeader token
        , url = baseUrl ++ "/items/" ++ itemId ++ "/metadata/tmdb"
        , body =
            Http.jsonBody
                (Encode.object
                    [ ( "TmdbId", Encode.int tmdbId )
                    , ( "Type", Encode.string type_ )
                    ]
                )
        , expect = Http.expectJson toMsg itemMetadataDecoder
        , timeout = Nothing
        , tracker = Nothing
        }


{-| POST /Items/:id/PlaybackInfo response (m33): PlayMethod
("DirectPlay" | "Transcode") and an optional server-relative
TranscodingUrl. -}
type alias PlaybackInfo =
    { playMethod : String
    , transcodingUrl : Maybe String
    , mediaSources : List MediaSource
    }


{-| m86: one MediaSource of PlaybackInfo (only the streams matter here). -}
type alias MediaSource =
    { mediaStreams : List MediaStream
    }


type alias MediaStream =
    { durationSeconds : Maybe Float
    }


mediaStreamDecoder : Decoder MediaStream
mediaStreamDecoder =
    Decode.map MediaStream
        (Decode.maybe (Decode.field "DurationSeconds" Decode.float))


mediaSourceDecoder : Decoder MediaSource
mediaSourceDecoder =
    Decode.map MediaSource
        (Decode.maybe (Decode.field "MediaStreams" (Decode.list mediaStreamDecoder)) |> Decode.map (Maybe.withDefault []))


playbackInfoDecoder : Decoder PlaybackInfo
playbackInfoDecoder =
    Decode.map3 PlaybackInfo
        (Decode.field "PlayMethod" Decode.string)
        (Decode.maybe (Decode.field "TranscodingUrl" Decode.string))
        (Decode.maybe (Decode.field "MediaSources" (Decode.list mediaSourceDecoder)) |> Decode.map (Maybe.withDefault []))


{-| m86: authoritative total duration (seconds) from the probed media
streams - the longest stream duration. Used as the player's real duration
when the browser's own <video> duration is unknown/growing (chunked
direct-play, in-progress HLS playlists). -}
playbackDurationSeconds : PlaybackInfo -> Maybe Float
playbackDurationSeconds pi =
    pi.mediaSources
        |> List.concatMap .mediaStreams
        |> List.filterMap .durationSeconds
        |> List.maximum


{-| m70: one entry of GET /Items/:id/subtitles (external file or embedded
stream, both served as WebVTT via /stream/:id/subtitle/:index). -}
type alias SubtitleEntry =
    { index : Int
    , language : Maybe String
    , file : Maybe String
    , format : String
    , embedded : Bool
    }


subtitleEntryDecoder : Decoder SubtitleEntry
subtitleEntryDecoder =
    Decode.map5 SubtitleEntry
        (Decode.field "index" Decode.int)
        (Decode.maybe (Decode.field "language" Decode.string))
        (Decode.maybe (Decode.field "file" Decode.string))
        (Decode.field "format" Decode.string)
        -- external-file entries omit "embedded" entirely (m70 fix)
        (Decode.map (Maybe.withDefault False) (Decode.maybe (Decode.field "embedded" Decode.bool)))


{-| m75: GET /Items/:id/Intro - the intro marker of an item as
(startSeconds, endSeconds), or nulls when none is detectable. -}
introDecoder : Decoder (Maybe ( Float, Float ))
introDecoder =
    Decode.map2 (\s e -> Maybe.map2 (\a b -> ( a / 1e7, b / 1e7 )) s e)
        (Decode.maybe (Decode.field "StartPositionTicks" (Decode.map toFloat Decode.int)))
        (Decode.maybe (Decode.field "EndPositionTicks" (Decode.map toFloat Decode.int)))


{-| m75: GET /Items/:id/Intro - intro range in seconds (Nothing when the
server found no intro). -}
fetchIntro : Maybe String -> String -> (Result Http.Error (Maybe ( Float, Float )) -> msg) -> Cmd msg
fetchIntro token itemId toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/Items/" ++ itemId ++ "/Intro"
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg introDecoder
        , timeout = Nothing
        , tracker = Nothing
        }


{-| m70: GET /Items/:id/subtitles - the subtitle sources of an item. -}
fetchSubtitles : Maybe String -> String -> (Result Http.Error (List SubtitleEntry) -> msg) -> Cmd msg
fetchSubtitles token itemId toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/items/" ++ itemId ++ "/subtitles"
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg (Decode.list subtitleEntryDecoder)
        , timeout = Nothing
        , tracker = Nothing
        }


{-| m70/m89: VTT URL for one subtitle source. m109: token appended as
query param since <track> elements cannot carry auth headers. -}
subtitleUrl : Maybe String -> String -> Int -> String
subtitleUrl token itemId index =
    baseUrl
        ++ "/stream/" ++ itemId ++ "/subtitle/" ++ String.fromInt index
        ++ tokenQuery token


{-| m33: POST /Items/:id/PlaybackInfo (empty JSON body, auth header) so the
player can pick DirectPlay (/stream/:id) vs Transcode (TranscodingUrl). -}
fetchPlaybackInfo : Maybe String -> String -> (Result Http.Error PlaybackInfo -> msg) -> Cmd msg
fetchPlaybackInfo token itemId toMsg =
    Http.request
        { method = "POST"
        , headers = authHeader token ++ [ Http.header "Content-Type" "application/json" ]
        , url = baseUrl ++ "/Items/" ++ itemId ++ "/PlaybackInfo"
        , body = Http.jsonBody (Encode.object [])
        , expect = Http.expectJson toMsg playbackInfoDecoder
        , timeout = Nothing
        , tracker = Nothing
        }


{-| m33/m89: absolute media URL for a server-relative path (e.g. a
TranscodingUrl). m109: token appended as query param since hls.js and
<video> cannot carry Authorization headers. Handles paths that already
have query params (uses & instead of ?). -}
transcodingSrc : Maybe String -> String -> String -> String
transcodingSrc token base path =
    let
        separator = if String.contains "?" path then "&" else "?"
        tokParam =
            case token of
                Just t ->
                    if String.isEmpty t then ""
                    else separator ++ "api_key=" ++ Url.percentEncode t
                Nothing -> ""
    in
    base ++ path ++ tokParam


{-| m32/m89: stream URL for direct play; the session cookie authenticates
the <video src> (which cannot carry the X-Emby-Token header), so the
token is appended as ?api_key= (m109 — the parameter was previously
accepted but ignored, breaking playback when the session cookie was
absent or SameSite-blocked). -}
streamUrl : Maybe String -> String -> String
streamUrl token id =
    baseUrl ++ "/stream/" ++ id ++ tokenQuery token


{-| m106: stream URL with version query parameter for multi-version items.
0-based index into the item's Versions list (from backend), default 0.
-}
streamUrlVersion : Maybe String -> String -> Int -> String
streamUrlVersion token id n =
    streamUrl token id ++ (if n == 0 then "" else "&version=" ++ String.fromInt n)


{-| m109: append the auth token as a query param for <video>/<img> tags
that cannot carry Authorization headers. Returns "" when no token. -}
tokenQuery : Maybe String -> String
tokenQuery mTok =
    case mTok of
        Just t ->
            if String.isEmpty t then ""
            else "?api_key=" ++ Url.percentEncode t
        Nothing -> ""


{-| One media request from GET /Requests (m20a/m20b backend, PascalCase).
m27: downloadDir is the download location stamped at creation (DownloadDir).
m37: progress / torrentState are live Deluge values (Progress / TorrentState). -}
type alias RequestEntry =
    { id : String
    , title : String
    , year : Maybe Int
    , mediaType : String
    , status : String
    , sizeBytes : Maybe Int
    , sourceRelease : Maybe String
    , createdAt : String
    , downloadDir : Maybe String
    , progress : Maybe Float
    , torrentState : Maybe String
    , season : Maybe Int
    , episode : Maybe Int
    , error : Maybe String  -- server-provided failure reason (Error field, m107)
    }


requestEntryDecoder : Decoder RequestEntry
requestEntryDecoder =
    -- (map2/map8 only: the pinned elm/json has no map9/required/optional)
    Decode.map2 (\r e -> { r | error = e })
        (Decode.map2 (\r d -> { r | downloadDir = d })
            (Decode.map2 (\r p -> { r | progress = p })
                (Decode.map2 (\r ts -> { r | torrentState = ts })
                    (Decode.map2 (\r e -> { r | episode = e })
                        (Decode.map2 (\r sn -> { r | season = sn })
                            (Decode.map8 (\i t y m s sz sr c -> RequestEntry i t y m s sz sr c Nothing Nothing Nothing Nothing Nothing Nothing)
                                (Decode.field "Id" Decode.string)
                                (Decode.field "Title" Decode.string)
                                (Decode.maybe (Decode.field "Year" Decode.int))
                                (Decode.field "MediaType" Decode.string)
                                (Decode.field "Status" Decode.string)
                                (Decode.maybe (Decode.field "SizeBytes" Decode.int))
                                (Decode.maybe (Decode.field "SourceRelease" Decode.string))
                                (Decode.field "CreatedAt" Decode.string)
                            )
                            (Decode.maybe (Decode.field "Season" Decode.int))
                        )
                        (Decode.maybe (Decode.field "Episode" Decode.int))
                    )
                    (Decode.maybe (Decode.field "TorrentState" Decode.string))
                )
                (Decode.maybe (Decode.field "Progress" Decode.float))
            )
            (Decode.maybe (Decode.field "DownloadDir" Decode.string))
        )
        (Decode.maybe (Decode.field "Error" Decode.string))


{-| A tracker (Jackett indexer) from GET /Trackers. `ApiKey` is null for
non-admins on the server side and is not modelled here. -}
type alias Tracker =
    { id : String
    , name : String
    , url : String
    , enabled : Bool
    }


trackerDecoder : Decoder Tracker
trackerDecoder =
    Decode.map4 Tracker
        (Decode.field "Id" Decode.string)
        (Decode.field "Name" Decode.string)
        (Decode.field "Url" Decode.string)
        (Decode.field "Enabled" Decode.bool)


{-| One Torznab release from GET /Indexers/Search (m21/m26, field IndexerId)
or the legacy GET /Trackers/:id/Search (field TrackerId). -}
type alias Release =
    { title : String
    , sizeBytes : Maybe Int
    , seeders : Maybe Int
    , downloadUrl : Maybe String
    , magnet : Maybe String
    , trackerId : String
    , indexerName : Maybe String  -- m90: from IndexerName/Indexer, rows show the name not the UUID
    }


releaseDecoder : Decoder Release
releaseDecoder =
    Decode.map7 Release
        (Decode.field "Title" Decode.string)
        (Decode.maybe (Decode.field "SizeBytes" Decode.int))
        (Decode.maybe (Decode.field "Seeders" Decode.int))
        (Decode.maybe (Decode.field "DownloadUrl" Decode.string))
        (Decode.maybe (Decode.field "Magnet" Decode.string))
        -- m28: /Indexers/Search results carry IndexerId, legacy tracker
        -- search carries TrackerId -- accept either
        (Decode.oneOf
            [ Decode.field "IndexerId" Decode.string
            , Decode.field "TrackerId" Decode.string
            ]
        )
        (Decode.maybe
            (Decode.oneOf
                [ Decode.field "IndexerName" Decode.string
                , Decode.field "Indexer" Decode.string
                ]
            )
        )


{-| m28/m107: the /Indexers/Search response is an ENVELOPE
`{"Results": [...], "Errors": {...}}`, not a bare array. The Errors object
maps indexer name -> error message for indexers that failed; surfaced in
the UI as a warning banner. -}
type alias SearchResults =
    { releases : List Release
    , errors : List ( String, String )
    }


searchResultsDecoder : Decoder SearchResults
searchResultsDecoder =
    Decode.map2 SearchResults
        (Decode.field "Results" (Decode.list releaseDecoder))
        (Decode.maybe (Decode.field "Errors" (Decode.dict Decode.string))
            |> Decode.map (Maybe.map Dict.toList >> Maybe.withDefault [])
        )


{-| Body of POST /Requests: Title is required, everything else optional. -}
type alias CreateRequestPayload =
    { title : String
    , year : Maybe Int
    , tmdbId : Maybe Int
    , season : Maybe Int
    , episode : Maybe Int
    , mediaType : Maybe String
    , trackerId : Maybe String
    , release : Maybe String
    , sizeBytes : Maybe Int
    , magnet : Maybe String
    , downloadUrl : Maybe String
    , seeders : Maybe Int
    }


encodeMaybe : String -> (a -> Encode.Value) -> Maybe a -> List ( String, Encode.Value )
encodeMaybe key enc maybeVal =
    case maybeVal of
        Just v ->
            [ ( key, enc v ) ]

        Nothing ->
            []


encodeCreateRequest : CreateRequestPayload -> Encode.Value
encodeCreateRequest p =
    Encode.object <|
        [ ( "Title", Encode.string p.title ) ]
            ++ encodeMaybe "Year" Encode.int p.year
            ++ encodeMaybe "TmdbId" Encode.int p.tmdbId
            ++ encodeMaybe "Season" Encode.int p.season
            ++ encodeMaybe "Episode" Encode.int p.episode
            ++ encodeMaybe "Type" Encode.string p.mediaType
            ++ encodeMaybe "TrackerId" Encode.string p.trackerId
            ++ encodeMaybe "Release" Encode.string p.release
            ++ encodeMaybe "SizeBytes" Encode.int p.sizeBytes
            ++ encodeMaybe "Magnet" Encode.string p.magnet
            ++ encodeMaybe "DownloadUrl" Encode.string p.downloadUrl
            ++ encodeMaybe "Seeders" Encode.int p.seeders


{-| m93: POST /Users/Logout — revoke the session server-side (the HttpOnly
fms_session cookie can only be cleared by the server). Fire-and-forget. -}
logout : Maybe String -> msg -> Cmd msg
logout token toMsg =
    Http.request
        { method = "POST"
        , headers = authHeader token
        , url = baseUrl ++ "/Users/Logout"
        , body = Http.emptyBody
        , expect = Http.expectWhatever (\_ -> toMsg)
        , timeout = Just 5000
        , tracker = Nothing
        }


{-| GET /Requests -> the {"Requests": [...]} envelope (non-admins get only
their own requests). m92: also carries the optional top-level DownloaderError
(set when the Deluge status poll failed, so the UI can warn instead of
showing stale null progress). -}
type alias RequestsPage =
    { entries : List RequestEntry
    , downloaderError : Maybe String
    }


requestsPageDecoder : Decoder RequestsPage
requestsPageDecoder =
    Decode.map2 RequestsPage
        (Decode.field "Requests" (Decode.list requestEntryDecoder))
        (Decode.maybe (Decode.field "DownloaderError" Decode.string))


fetchRequests : Maybe String -> (Result Http.Error RequestsPage -> msg) -> Cmd msg
fetchRequests token toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/Requests"
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg requestsPageDecoder
        , timeout = Just 15000
        , tracker = Nothing
        }


{-| GET /Trackers -> the tracker list (ApiKey redacted server-side for
non-admins). -}
fetchTrackers : Maybe String -> (Result Http.Error (List Tracker) -> msg) -> Cmd msg
fetchTrackers token toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/Trackers"
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg (Decode.list trackerDecoder)
        , timeout = Just 15000
        , tracker = Nothing
        }


{-| GET /Trackers/:id/Search?q=..&type=movie -> matching Torznab releases. -}
searchReleases : Maybe String -> String -> String -> (Result Http.Error (List Release) -> msg) -> Cmd msg
searchReleases token trackerId query toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/Trackers/" ++ trackerId ++ "/Search?q=" ++ Url.percentEncode query ++ "&type=movie"
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg (Decode.list releaseDecoder)
        , timeout = Just 15000
        , tracker = Nothing
        }


{-| POST /Requests. The msg carries the HTTP status code alongside the
result so the caller can distinguish 409 (duplicate) from other errors:
`toMsg code result`. m107: for non-401/409 error statuses the server's
error message is extracted from the response body and carried in
`Http.BadBody` so the UI can show the actual rejection reason instead of
a generic message. -}
createRequest : Maybe String -> CreateRequestPayload -> (Int -> Result Http.Error RequestEntry -> msg) -> Cmd msg
createRequest token payload toMsg =
    Http.request
        { method = "POST"
        , headers = authHeader token
        , url = baseUrl ++ "/Requests"
        , body = Http.jsonBody (encodeCreateRequest payload)
        , expect =
            Http.expectStringResponse
                (\result ->
                    case result of
                        Ok ( code, entry ) ->
                            toMsg code (Ok entry)

                        Err err ->
                            toMsg (errorCodeOf err) (Err err)
                )
                entryResultOf
        , timeout = Just 15000
        , tracker = Nothing
        }


errorCodeOf : Http.Error -> Int
errorCodeOf err =
    case err of
        Http.BadStatus code ->
            code

        _ ->
            0


{-| m107: extract a human-readable error message from a server error
response body. Tries common JSON error shapes (Error/Message/error/
message fields), then falls back to the raw body text (if short enough).
-}
decodeServerError : String -> Maybe String
decodeServerError body =
    let
        tryField field =
            Decode.decodeString (Decode.field field Decode.string) body
                |> Result.toMaybe

        trimmed =
            String.trim body

        fallback =
            if String.isEmpty trimmed || String.length trimmed > 200 then
                Nothing

            else
                Just trimmed
    in
    case tryField "Error" of
        Just msg ->
            Just msg

        Nothing ->
            case tryField "Message" of
                Just msg ->
                    Just msg

                Nothing ->
                    case tryField "error" of
                        Just msg ->
                            Just msg

                        Nothing ->
                            case tryField "message" of
                                Just msg ->
                                    Just msg

                                Nothing ->
                                    fallback


entryResultOf : Http.Response String -> Result Http.Error ( Int, RequestEntry )
entryResultOf resp =
    case resp of
        Http.BadUrl_ u ->
            Err (Http.BadUrl u)

        Http.Timeout_ ->
            Err Http.Timeout

        Http.NetworkError_ ->
            Err Http.NetworkError

        Http.BadStatus_ md body ->
            if md.statusCode == 200 || md.statusCode == 201 then
                case decodeEntry body of
                    Ok entry ->
                        Ok ( md.statusCode, entry )

                    Err e ->
                        Err e

            else if md.statusCode == 401 || md.statusCode == 409 then
                -- keep these as BadStatus so isUnauthorized / duplicate
                -- detection in the caller keeps working
                Err (Http.BadStatus md.statusCode)

            else
                -- m107: surface the server's actual error message
                case decodeServerError body of
                    Just msg ->
                        Err (Http.BadBody msg)

                    Nothing ->
                        Err (Http.BadStatus md.statusCode)

        Http.GoodStatus_ md body ->
            case decodeEntry body of
                Ok entry ->
                    Ok ( md.statusCode, entry )

                Err e ->
                    Err e


decodeEntry : String -> Result Http.Error RequestEntry
decodeEntry body =
    case Decode.decodeString requestEntryDecoder body of
        Ok entry ->
            Ok entry

        Err err ->
            Err (Http.BadBody (Decode.errorToString err))


{-| One entry of GET /Discover/Popular (m26): a TMDB popular movie/show
with a ready-to-use PosterUrl. -}
type alias DiscoverItem =
    { id : String
    , name : String
    , originalName : Maybe String
    , originalLanguage : Maybe String
    , mediaType : String
    , year : Maybe Int
    , overview : Maybe String
    , vote : Maybe Float
    , posterUrl : Maybe String
    }


discoverItemDecoder : Decoder DiscoverItem
discoverItemDecoder =
    Decode.map8
        (\id name originalName originalLanguage mediaType year overview vote ->
            Decode.map (DiscoverItem id name originalName originalLanguage mediaType year overview vote)
                (Decode.maybe (Decode.field "PosterUrl" Decode.string))
        )
        (Decode.field "Id" Decode.string)
        (Decode.field "Name" Decode.string)
        (Decode.maybe (Decode.field "OriginalName" Decode.string))
        (Decode.maybe (Decode.field "OriginalLanguage" Decode.string))
        (Decode.field "Type" Decode.string)
        (Decode.maybe (Decode.field "ProductionYear" Decode.int))
        (Decode.maybe (Decode.field "Overview" Decode.string))
        (Decode.maybe (Decode.field "VoteAverage" Decode.float))
        |> Decode.andThen identity


{-| GET /Discover/Popular -> (movies, shows) from the {"Movies":..,"Shows":..}
envelope. -}
fetchDiscoverPopular : Maybe String -> (Result Http.Error ( List DiscoverItem, List DiscoverItem ) -> msg) -> Cmd msg
fetchDiscoverPopular token toMsg =
    fetchDiscoverSection token "/Discover/Popular" toMsg


{-| m59: GET /Discover/Search?q=.. -> (movies, shows), same envelope as
/Discover/Popular. The Discover tab shows these as TMDB cards; clicking a
card triggers the indexer (torrent) search for that title. -}
fetchDiscoverSearch : Maybe String -> String -> (Result Http.Error ( List DiscoverItem, List DiscoverItem ) -> msg) -> Cmd msg
fetchDiscoverSearch token query toMsg =
    fetchDiscoverSection token ("/Discover/Search?q=" ++ Url.percentEncode query) toMsg


fetchDiscoverSection : Maybe String -> String -> (Result Http.Error ( List DiscoverItem, List DiscoverItem ) -> msg) -> Cmd msg
fetchDiscoverSection token path toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ path
        , body = Http.emptyBody
        , expect =
            Http.expectJson toMsg
                (Decode.map2 (\m s -> ( m, s ))
                    (Decode.field "Movies" (Decode.list discoverItemDecoder))
                    (Decode.field "Shows" (Decode.list discoverItemDecoder))
                )
        , timeout = Just 15000
        , tracker = Nothing
        }


{-| GET /Indexers/Search?q=..&q=..&type=movie[&indexerId=..] (m26/m28):
with `Nothing` the server searches ALL enabled indexers; with `Just`
only that one. The response is the {Results, Errors} envelope (m28).
m66: `queries` is a LIST -- one repeated @q=@ param per query (the
English display title AND the TMDB original title); the server searches
each and merges the results, so original-language releases (e.g.
Spanish "El laberinto del fauno" for Pan's Labyrinth) show up too. -}
searchIndexers : Maybe String -> Maybe String -> List String -> (Result Http.Error SearchResults -> msg) -> Cmd msg
searchIndexers token mIndexerId queries toMsg =
    searchIndexersUrl token
        (case mIndexerId of
            Just iid ->
                "/Indexers/Search?" ++ qParams queries ++ "&type=movie&indexerId=" ++ Url.percentEncode iid

            Nothing ->
                "/Indexers/Search?" ++ qParams queries ++ "&type=movie"
        )
        toMsg


{-| Repeated @q=<enc>@ params, one per query (m66). -}
qParams : List String -> String
qParams queries =
    String.join "&" (List.map (\q -> "q=" ++ Url.percentEncode q) queries)


{-| m60: TV search for one episode or a season pack from the Discover
tab: @type=tv@ plus torznab @season@/@ep@ params. m66: `queries` is a
list (English series name + original name), each sent as its own @q=. -}
searchIndexersTv : Maybe String -> List String -> Int -> Maybe Int -> (Result Http.Error SearchResults -> msg) -> Cmd msg
searchIndexersTv token queries season mEp toMsg =
    searchIndexersUrl token
        ("/Indexers/Search?" ++ qParams queries
            ++ "&type=tv&season=" ++ String.fromInt season
            ++ (case mEp of
                    Just ep ->
                        "&ep=" ++ String.fromInt ep

                    Nothing ->
                        ""
               )
        )
        toMsg


searchIndexersUrl : Maybe String -> String -> (Result Http.Error SearchResults -> msg) -> Cmd msg
searchIndexersUrl token url toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ url
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg searchResultsDecoder
        , timeout = Just 15000
        , tracker = Nothing
        }


{-| m47: one hit of GET /Series/Search (the discoverEntry shape with
Type = "Series"). -}
type alias SeriesHit =
    { id : String
    , name : String
    , year : Maybe Int
    , overview : Maybe String
    , posterUrl : Maybe String
    }


seriesHitDecoder : Decoder SeriesHit
seriesHitDecoder =
    Decode.map5 SeriesHit
        (Decode.field "Id" Decode.string)
        (Decode.field "Name" Decode.string)
        (Decode.maybe (Decode.field "ProductionYear" Decode.int))
        (Decode.maybe (Decode.field "Overview" Decode.string))
        (Decode.maybe (Decode.field "PosterUrl" Decode.string))


{-| m47: one episode of GET /Series/:id/Episodes. `downloaded` is set by
the server when a matching library Episode item exists. -}
type alias SeriesEpisode =
    { episodeNumber : Int
    , name : Maybe String
    , overview : Maybe String
    , airDate : Maybe String
    , stillUrl : Maybe String
    , downloaded : Bool
    }


seriesEpisodeDecoder : Decoder SeriesEpisode
seriesEpisodeDecoder =
    Decode.map6 SeriesEpisode
        (Decode.field "EpisodeNumber" Decode.int)
        (Decode.maybe (Decode.field "Name" Decode.string))
        (Decode.maybe (Decode.field "Overview" Decode.string))
        (Decode.maybe (Decode.field "AirDate" Decode.string))
        (Decode.maybe (Decode.field "StillUrl" Decode.string))
        (Decode.field "Downloaded" Decode.bool)


type alias SeriesSeason =
    { seasonNumber : Int
    , name : Maybe String
    , episodes : List SeriesEpisode
    }


seriesSeasonDecoder : Decoder SeriesSeason
seriesSeasonDecoder =
    Decode.map3 SeriesSeason
        (Decode.field "SeasonNumber" Decode.int)
        (Decode.maybe (Decode.field "Name" Decode.string))
        (Decode.field "Episodes" (Decode.list seriesEpisodeDecoder))


{-| m47: the full series view payload of GET /Series/:id/Episodes. -}
type alias SeriesDetail =
    { id : String
    , name : Maybe String
    , year : Maybe Int
    , overview : Maybe String
    , posterUrl : Maybe String
    , seasons : List SeriesSeason
    }


seriesDetailDecoder : Decoder SeriesDetail
seriesDetailDecoder =
    Decode.map6 SeriesDetail
        (Decode.field "Id" Decode.string)
        (Decode.maybe (Decode.field "Name" Decode.string))
        (Decode.maybe (Decode.field "Year" Decode.int))
        (Decode.maybe (Decode.field "Overview" Decode.string))
        (Decode.maybe (Decode.field "PosterUrl" Decode.string))
        (Decode.field "Seasons" (Decode.list seriesSeasonDecoder))


{-| m47: GET /Series/Search?name=.. -> TMDB TV search hits. -}
fetchSeriesSearch : Maybe String -> String -> (Result Http.Error (List SeriesHit) -> msg) -> Cmd msg
fetchSeriesSearch token name toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/Series/Search?name=" ++ Url.percentEncode name
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg (Decode.list seriesHitDecoder)
        , timeout = Nothing
        , tracker = Nothing
        }


{-| m47: GET /Series/:id/Episodes -> seasons with per-episode Downloaded. -}
fetchSeriesEpisodes : Maybe String -> String -> (Result Http.Error SeriesDetail -> msg) -> Cmd msg
fetchSeriesEpisodes token seriesId toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/Series/" ++ Url.percentEncode seriesId ++ "/Episodes"
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg seriesDetailDecoder
        , timeout = Nothing
        , tracker = Nothing
        }


-- TORRENTS -----------------------------------------------------------------
-- Phase 6 torrent management UI, wired to the existing Torrents API:
-- GET /Torrents, GET /Torrents/Status, POST /Torrents/Magnet,
-- POST /Torrents/Url, POST /Torrents/:id/{Pause,Resume,Reannounce},
-- DELETE /Torrents/:id?deleteData=true|false. All shapes are PascalCase
-- (matching the Deluge-backed backend) with tolerant defaults.

{-| One torrent from GET /Torrents. Rates are bytes/s, Progress is 0-100,
Eta is seconds (huge sentinel means unknown/infinite), TotalSize/Downloaded
are bytes. -}
type alias TorrentInfo =
    { id : String
    , name : String
    , state : String
    , progress : Float
    , downloadRate : Float
    , uploadRate : Float
    , seeds : Int
    , peers : Int
    , totalSeeds : Int
    , totalPeers : Int
    , totalSize : Float
    , downloaded : Float
    , eta : Float
    , ratio : Float
    , savePath : String
    , distributedCopies : Float
    , totalDone : Float
    }


torrentField : String -> Decoder a -> a -> Decoder a
torrentField key dec fallback =
    Decode.map (Maybe.withDefault fallback) (Decode.maybe (Decode.field key dec))


mkTorrentInfo : String -> String -> String -> Float -> Float -> Float -> Int -> Int -> TorrentInfo
mkTorrentInfo id name state progress downloadRate uploadRate seeds peers =
    TorrentInfo id name state progress downloadRate uploadRate seeds peers 0 0 0 0 0 0 "" 0 0


torrentInfoDecoder : Decoder TorrentInfo
torrentInfoDecoder =
    -- map8 is the largest mapN in the pinned elm/json; the remaining fields
    -- are layered with map2. mkTorrentInfo fills the extra 9 fields with 0 /
    -- "" defaults before they are overwritten below.
    Decode.map2 (\t v -> { t | totalDone = v })
        (Decode.map2 (\t v -> { t | distributedCopies = v })
            (Decode.map2 (\t v -> { t | savePath = v })
                (Decode.map2 (\t v -> { t | ratio = v })
                    (Decode.map2 (\t v -> { t | eta = v })
                        (Decode.map2 (\t v -> { t | downloaded = v })
                            (Decode.map2 (\t v -> { t | totalSize = v })
                                (Decode.map2 (\t v -> { t | totalPeers = v })
                                    (Decode.map2 (\t v -> { t | totalSeeds = v })
                                        (Decode.map8 mkTorrentInfo
                                            (torrentField "Id" Decode.string "")
                                            (torrentField "Name" Decode.string "")
                                            (torrentField "State" Decode.string "")
                                            (torrentField "Progress" Decode.float 0)
                                            (torrentField "DownloadRate" Decode.float 0)
                                            (torrentField "UploadRate" Decode.float 0)
                                            (torrentField "Seeds" Decode.int 0)
                                            (torrentField "Peers" Decode.int 0)
                                        )
                                        (torrentField "TotalSeeds" Decode.int 0)
                                    )
                                    (torrentField "TotalPeers" Decode.int 0)
                                )
                                (torrentField "TotalSize" Decode.float 0)
                            )
                            (torrentField "Downloaded" Decode.float 0)
                        )
                        (torrentField "Eta" Decode.float 0)
                    )
                    (torrentField "Ratio" Decode.float 0)
                )
                (torrentField "SavePath" Decode.string "")
            )
            (torrentField "DistributedCopies" Decode.float 0)
        )
        (torrentField "TotalDone" Decode.float 0)


{-| GET /Torrents envelope: {"Torrents": [...], "TotalRecordCount": n,
"DownloaderError": string|null}. Also accepts a bare array. -}
type alias TorrentsPage =
    { torrents : List TorrentInfo
    , totalRecordCount : Int
    , downloaderError : Maybe String
    }


torrentsEnvelopeDecoder : Decoder TorrentsPage
torrentsEnvelopeDecoder =
    Decode.map2
        (\( ts, mCount ) err ->
            TorrentsPage ts (Maybe.withDefault (List.length ts) mCount) err
        )
        (Decode.map2 Tuple.pair
            (Decode.field "Torrents" (Decode.list torrentInfoDecoder))
            (Decode.maybe (Decode.field "TotalRecordCount" Decode.int))
        )
        (Decode.maybe (Decode.field "DownloaderError" Decode.string))


torrentsPageDecoder : Decoder TorrentsPage
torrentsPageDecoder =
    Decode.oneOf
        [ torrentsEnvelopeDecoder
        , Decode.list torrentInfoDecoder
            |> Decode.map (\ts -> TorrentsPage ts (List.length ts) Nothing)
        ]


fetchTorrents : Maybe String -> (Result Http.Error TorrentsPage -> msg) -> Cmd msg
fetchTorrents token toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/Torrents"
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg torrentsPageDecoder
        , timeout = Just 15000
        , tracker = Nothing
        }


{-| GET /Torrents/Status -> {"Ok": bool, "Connected": bool,
"Error": string|null, "Version": string|null}. -}
type alias TorrentConnectionStatus =
    { ok : Bool
    , connected : Bool
    , error : Maybe String
    , version : Maybe String
    }


torrentConnectionStatusDecoder : Decoder TorrentConnectionStatus
torrentConnectionStatusDecoder =
    Decode.map4 TorrentConnectionStatus
        (torrentField "Ok" Decode.bool False)
        (torrentField "Connected" Decode.bool False)
        (Decode.maybe (Decode.field "Error" Decode.string))
        (Decode.maybe (Decode.field "Version" Decode.string))


fetchTorrentStatus : Maybe String -> (Result Http.Error TorrentConnectionStatus -> msg) -> Cmd msg
fetchTorrentStatus token toMsg =
    Http.request
        { method = "GET"
        , headers = authHeader token
        , url = baseUrl ++ "/Torrents/Status"
        , body = Http.emptyBody
        , expect = Http.expectJson toMsg torrentConnectionStatusDecoder
        , timeout = Just 10000
        , tracker = Nothing
        }


{-| Response handler for torrent mutations: 2xx -> Ok, otherwise carry the
server's error message (keeping 401 as BadStatus so unauthorized redirects
to login keep working). -}
torrentUnitResultOf : Http.Response String -> Result Http.Error ()
torrentUnitResultOf resp =
    case resp of
        Http.BadUrl_ u ->
            Err (Http.BadUrl u)

        Http.Timeout_ ->
            Err Http.Timeout

        Http.NetworkError_ ->
            Err Http.NetworkError

        Http.BadStatus_ md body ->
            if md.statusCode == 401 then
                Err (Http.BadStatus 401)

            else
                case decodeServerError body of
                    Just msg ->
                        Err (Http.BadBody msg)

                    Nothing ->
                        Err (Http.BadStatus md.statusCode)

        Http.GoodStatus_ _ _ ->
            Ok ()


torrentExpectOk : (Result Http.Error () -> msg) -> Http.Expect msg
torrentExpectOk toMsg =
    Http.expectStringResponse toMsg torrentUnitResultOf


{-| Response handler for adding a torrent: reads {"Id": hash} when present
(empty string otherwise). -}
torrentIdResultOf : Http.Response String -> Result Http.Error String
torrentIdResultOf resp =
    case resp of
        Http.BadUrl_ u ->
            Err (Http.BadUrl u)

        Http.Timeout_ ->
            Err Http.Timeout

        Http.NetworkError_ ->
            Err Http.NetworkError

        Http.BadStatus_ md body ->
            if md.statusCode == 401 then
                Err (Http.BadStatus 401)

            else
                case decodeServerError body of
                    Just msg ->
                        Err (Http.BadBody msg)

                    Nothing ->
                        Err (Http.BadStatus md.statusCode)

        Http.GoodStatus_ _ body ->
            if String.isEmpty (String.trim body) then
                Ok ""

            else
                case Decode.decodeString (Decode.maybe (Decode.field "Id" Decode.string)) body of
                    Ok mId ->
                        Ok (Maybe.withDefault "" mId)

                    Err _ ->
                        Ok ""


torrentExpectId : (Result Http.Error String -> msg) -> Http.Expect msg
torrentExpectId toMsg =
    Http.expectStringResponse toMsg torrentIdResultOf


{-| POST /Torrents/Magnet with body {"Magnet": ..., "DownloadDir": ...}. -}
addTorrentMagnet : Maybe String -> String -> String -> (Result Http.Error String -> msg) -> Cmd msg
addTorrentMagnet token magnet downloadDir toMsg =
    Http.request
        { method = "POST"
        , headers = authHeader token
        , url = baseUrl ++ "/Torrents/Magnet"
        , body =
            Http.jsonBody
                (Encode.object
                    [ ( "Magnet", Encode.string magnet )
                    , ( "DownloadDir", Encode.string downloadDir )
                    ]
                )
        , expect = torrentExpectId toMsg
        , timeout = Just 30000
        , tracker = Nothing
        }


{-| POST /Torrents/Url with body {"Url": ..., "DownloadDir": ...}. -}
addTorrentUrl : Maybe String -> String -> String -> (Result Http.Error String -> msg) -> Cmd msg
addTorrentUrl token url downloadDir toMsg =
    Http.request
        { method = "POST"
        , headers = authHeader token
        , url = baseUrl ++ "/Torrents/Url"
        , body =
            Http.jsonBody
                (Encode.object
                    [ ( "Url", Encode.string url )
                    , ( "DownloadDir", Encode.string downloadDir )
                    ]
                )
        , expect = torrentExpectId toMsg
        , timeout = Just 30000
        , tracker = Nothing
        }


torrentAction : Maybe String -> String -> String -> (Result Http.Error () -> msg) -> Cmd msg
torrentAction token id suffix toMsg =
    Http.request
        { method = "POST"
        , headers = authHeader token
        , url = baseUrl ++ "/Torrents/" ++ Url.percentEncode id ++ "/" ++ suffix
        , body = Http.emptyBody
        , expect = torrentExpectOk toMsg
        , timeout = Just 15000
        , tracker = Nothing
        }


pauseTorrent : Maybe String -> String -> (Result Http.Error () -> msg) -> Cmd msg
pauseTorrent token id toMsg =
    torrentAction token id "Pause" toMsg


resumeTorrent : Maybe String -> String -> (Result Http.Error () -> msg) -> Cmd msg
resumeTorrent token id toMsg =
    torrentAction token id "Resume" toMsg


reannounceTorrent : Maybe String -> String -> (Result Http.Error () -> msg) -> Cmd msg
reannounceTorrent token id toMsg =
    torrentAction token id "Reannounce" toMsg


{-| DELETE /Torrents/:id?deleteData=true|false. -}
removeTorrent : Maybe String -> String -> Bool -> (Result Http.Error () -> msg) -> Cmd msg
removeTorrent token id deleteData toMsg =
    Http.request
        { method = "DELETE"
        , headers = authHeader token
        , url =
            baseUrl
                ++ "/Torrents/"
                ++ Url.percentEncode id
                ++ "?deleteData="
                ++ (if deleteData then
                        "true"

                    else
                        "false"
                   )
        , body = Http.emptyBody
        , expect = torrentExpectOk toMsg
        , timeout = Just 30000
        , tracker = Nothing
        }
