module Update exposing (searchQueries, update)

import Api
import Http
import Ports
import Types
    exposing
        ( Model
        , Msg(..)
        , NowPlaying(..)
        , Screen(..)
        , Tab(..)
        , VideoState
        , initialVideoState
        )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        NavigateTo screen ->
            ( { model | screen = screen, userMenuOpen = False }
            , Cmd.batch
                [ if screen == Requests && List.isEmpty model.myRequests then
                    fetchRequestsData model.token

                  else
                    Cmd.none
                , if screen == Requests && List.isEmpty model.trackers then
                    Api.fetchTrackers model.token GotTrackers  -- m89: names for the torrent list

                  else
                    Cmd.none
                , if screen == Torrents then
                    Cmd.batch
                        [ Api.fetchTorrents model.token GotTorrents
                        , Api.fetchTorrentStatus model.token GotTorrentStatus
                        ]

                  else
                    Cmd.none
                ]
            )

        GoBack ->
            -- Swap screen and previousScreen so repeated back presses
            -- toggle between the last two screens instead of getting stuck.
            ( { model
                | screen = model.previousScreen
                , previousScreen = model.screen
                , userMenuOpen = False
              }
            , Cmd.none
            )

        OpenDetail titleId ->
            ( { model | screen = Detail, activeId = titleId }, Cmd.none )

        OpenPlayer ->
            ( { model | screen = Player, nowPlaying = DemoPlaying, previousScreen = model.screen }
            , Cmd.none
            )

        OpenRealDetail item ->
            -- m55: episode cards (seriesName set) also resolve the series
            -- (search -> episodes) so the detail page can show the series view
            let
                seriesCmd =
                    case item.seriesName of
                        Just name ->
                            Api.fetchSeriesSearch model.token name GotSeriesSearch

                        Nothing ->
                            Cmd.none
            in
            ( { model
                | screen = RealDetail
                , activeRealItem = Just item
                , itemMeta = Nothing
                , seriesDetail = Nothing
                , seriesSeason = Nothing
                , previousScreen = model.screen
                , selectedVersion = 0  -- m106: reset to first version when opening a new detail page
              }
              -- m34: fetch the stored TMDB metadata for the detail page
            , Cmd.batch
                [ Api.fetchItemMetadata model.token item.id GotItemMetadata
                , seriesCmd
                ]
            )

        OpenMetaPicker item ->
            ( { model | metaPickerFor = Just item, metaQuery = "", metaResults = [], metaBusy = False, metaNote = Nothing }
            , Cmd.none
            )

        CloseMetaPicker ->
            ( { model | metaPickerFor = Nothing, metaResults = [], metaNote = Nothing }
            , Cmd.none
            )

        SetMetaQuery q ->
            ( { model | metaQuery = q }, Cmd.none )

        SelectVersion n ->
            ( { model | selectedVersion = n }, Cmd.none )

        MetaSearchSubmit ->
            case model.metaPickerFor of
                Nothing ->
                    ( model, Cmd.none )

                Just item ->
                    let
                        ty =
                            if String.toLower item.itemType == "episode" then
                                "tv"

                            else
                                "movie"
                    in
                    ( { model | metaBusy = True, metaNote = Nothing, metaRetried = False, metaType = ty }
                    , Api.fetchRemoteSearch model.token model.metaQuery ty GotRemoteSearch
                    )

        GotRemoteSearch result ->
            case result of
                Ok rs ->
                    ( { model | metaResults = rs, metaBusy = False, metaRetried = False }
                    , Cmd.none
                    )

                Err _ ->
                    -- m92: one automatic retry before showing SEARCH FAILED
                    -- (transient TMDB/rate-limit blips are common)
                    if model.metaRetried then
                        ( { model | metaBusy = False, metaRetried = False, metaNote = Just "SEARCH FAILED" }
                        , Cmd.none
                        )

                    else
                        ( { model | metaBusy = True, metaRetried = True, metaNote = Just "RETRYING..." }
                        , Api.fetchRemoteSearch model.token model.metaQuery model.metaType GotRemoteSearch
                        )

        PickTmdb r ->
            case model.metaPickerFor of
                Nothing ->
                    ( model, Cmd.none )

                Just item ->
                    let
                        ty =
                            if String.toLower item.itemType == "episode" then
                                "tv"

                            else
                                "movie"
                    in
                    ( { model | metaBusy = True, metaNote = Nothing }
                    , Api.setItemTmdb model.token item.id r.tmdbId ty GotSetTmdb
                    )

        GotSetTmdb result ->
            case result of
                Ok meta ->
                    let
                        refreshMeta =
                            case model.activeRealItem of
                                Just it ->
                                    Api.fetchItemMetadata model.token it.id GotItemMetadata

                                Nothing ->
                                    Cmd.none

                        -- m113: push the new title onto the open detail item
                        -- too, so the old release name cannot linger while
                        -- the refetches are in flight
                        syncItem it =
                            case meta.title of
                                Just t ->
                                    { it | displayTitle = t }

                                Nothing ->
                                    it
                    in
                    ( { model
                        | itemMeta = Just meta
                        , activeRealItem = Maybe.map syncItem model.activeRealItem
                        , metaBusy = False
                        , metaNote = Just "METADATA UPDATED"
                        , metaResults = []
                      }
                    -- m113: force a reset of ALL feeds (library, new,
                    -- popular, continue-watching, requests), not just the
                    -- library -- the home hero and the rows cache
                    -- displayTitle and kept showing the old release name
                    -- after a metadata update
                    , Cmd.batch [ fetchAll model.token, refreshMeta ]
                      )

                Err _ ->
                    ( { model | metaBusy = False, metaNote = Just "UPDATE FAILED" }
                    , Cmd.none
                    )

        GotItemMetadata result ->
            case result of
                Ok meta ->
                    ( { model | itemMeta = Just meta }, Cmd.none )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( { model | itemMeta = Nothing }, Cmd.none )

        OpenSeries name ->
            -- m47: series view -- resolve the TMDB id, then fetch episodes
            ( { model | screen = SeriesView name, seriesHits = [], seriesDetail = Nothing, previousScreen = Shows }
            , Api.fetchSeriesSearch model.token name GotSeriesSearch
            )

        GotSeriesSearch result ->
            case result of
                Ok hits ->
                    let
                        cmd =
                            case List.head hits of
                                Just hit ->
                                    Api.fetchSeriesEpisodes model.token hit.id GotSeriesEpisodes

                                Nothing ->
                                    Cmd.none
                    in
                    ( { model | seriesHits = hits, needsAuth = False }, cmd )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( { model | seriesHits = [] }, Cmd.none )

        SetSeriesSeason n ->
            ( { model | seriesSeason = Just n }, Cmd.none )

        GotSeriesEpisodes result ->
            case result of
                Ok detail ->
                    -- m54: default the season box to the season containing
                    -- the first downloaded episode, else the first season
                    ( { model
                        | seriesDetail = Just detail
                        , seriesSeason =
                            if model.seriesSeason == Nothing then
                                defaultSeriesSeason detail.seasons

                            else
                                model.seriesSeason
                        , reqSearching = False
                        , needsAuth = False
                      }
                    , Cmd.none
                    )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( { model | seriesDetail = Nothing }, Cmd.none )

        OpenRealPlayer item ->
            ( { model
                | screen = Player
                , nowPlaying = RealPlaying item
                , playSrc = Nothing
                , playDuration = Nothing
                , subtitles = []
                , intro = Nothing
                , ccOn = False
                , videoState = initialVideoState
                , endedHandled = False
                , controlsVisible = True
                , idleTime = 0
                , previousScreen = model.screen
                , resumeProgress =
                    model.continueWatching
                        |> List.filter (\c -> c.id == item.id)
                        |> List.head
                        |> Maybe.map .progress
              }
              -- m33: ask PlaybackInfo whether to direct-play or transcode
            , Cmd.batch
                [ Api.fetchPlaybackInfo model.token item.id GotPlaybackInfo
                , Api.fetchSubtitles model.token item.id GotSubtitles
                , Api.fetchIntro model.token item.id GotIntro
                , -- m74: next-episode needs the series payload; fetch it when
                  -- the player was not opened from the series page
                  if isEpisodeItem item && not (seriesDetailMatches model item) then
                    Api.fetchSeriesSearch model.token (Maybe.withDefault "" item.seriesName) GotSeriesSearch

                  else
                    Cmd.none
                ]
            )

        GotSubtitles result ->
            case result of
                Ok subs ->
                    -- m70: default ON for English if present, else the first
                    -- track; the <track default> attribute shows it initially
                    ( { model | subtitles = subs, ccOn = True }, Cmd.none )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( { model | subtitles = [] }, Cmd.none )

        GotIntro result ->
            case result of
                Ok mi ->
                    ( { model | intro = mi }, Cmd.none )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( { model | intro = Nothing }, Cmd.none )

        SkipIntro ->
            -- m75: jump to the end of the intro range
            case model.intro of
                Just ( _, end ) ->
                    ( model, Ports.videoCommand { action = "seek", value = end } )

                Nothing ->
                    ( model, Cmd.none )

        PlayNextEpisode ->
            -- m74: play the next downloaded episode of the same series
            case nowPlayingItem model of
                Just item ->
                    case Types.nextEpisodeItem model.library model.seriesDetail item of
                        Just next ->
                            update (OpenRealPlayer next) model

                        Nothing ->
                            ( model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        ToggleCC ->
            -- m70: cycle off -> first track -> off (index = -1 means off)
            let
                n =
                    List.length model.subtitles

                next =
                    if not model.ccOn then
                        0

                    else
                        -1
            in
            ( { model | ccOn = not model.ccOn }
            , Ports.videoCommand { action = "subtitle", value = toFloat next }
            )

        GotPlaybackInfo result ->
            case result of
                Ok pi ->
                    -- m33: Transcode -> use the TranscodingUrl (cookie auth);
                    -- DirectPlay -> playSrc stays Nothing (plain /stream/:id)
                    -- m86: also capture the probed real duration so the seek
                    -- bar/clock use it instead of the browser's growing one.
                    let
                        src =
                            if pi.playMethod == "Transcode" then
                                Maybe.map (Api.transcodingSrc model.token Api.baseUrl) pi.transcodingUrl

                            else
                                Nothing
                    in
                    ( { model | playSrc = src, playDuration = Api.playbackDurationSeconds pi }, Cmd.none )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( { model | playSrc = Nothing }, Cmd.none )

        BackFromPlayer ->
            case model.nowPlaying of
                RealPlaying item ->
                    ( { model
                        | screen = model.previousScreen
                        , continueWatching =
                            upsertContinueWatching item model.videoState model.continueWatching
                      }
                    , Ports.videoCommand { action = "pause", value = 0 }
                    )

                DemoPlaying ->
                    ( { model | screen = model.previousScreen }, Cmd.none )

        ToggleUserMenu ->
            ( { model | userMenuOpen = not model.userMenuOpen }, Cmd.none )

        CloseUserMenu ->
            ( { model | userMenuOpen = False }, Cmd.none )

        SetFilter filter ->
            ( { model | filter = filter }, Cmd.none )

        SetMovieGenreFilter mg ->
            ( { model | movieGenreFilter = mg }, Cmd.none )

        CycleMovieSort ->
            -- az -> za -> new -> az
            let
                next =
                    case model.movieSort of
                        "az" ->
                            "za"

                        "za" ->
                            "new"

                        _ ->
                            "az"
            in
            ( { model | movieSort = next }, Cmd.none )

        SetSearch query ->
            ( { model | search = query }, Cmd.none )

        SetTab tab ->
            case tab of
                Mine ->
                    ( { model | requestsTab = tab, reqLiveSearchAcc = Nothing, reqSearchPending = Nothing, reqSearching = False, reqCreating = False, reqIndexerErrors = [] }, Api.fetchRequests model.token GotRequests )

                Discover ->
                    ( { model | requestsTab = tab, reqLiveSearchAcc = Nothing, reqSearchPending = Nothing, reqSearching = False, reqCreating = False, reqIndexerErrors = [] }
                    , if List.isEmpty model.trackers then
                        Api.fetchTrackers model.token GotTrackers

                      else
                        Cmd.none
                    )

        GotRequests result ->
            case result of
                Ok rs ->
                    ( { model | myRequests = rs.entries, downloaderError = rs.downloaderError, needsAuth = False }, Cmd.none )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        -- m107: surface fetch errors instead of failing silently
                        ( { model | reqNotice = Just (requestErrorNotice "FETCH FAILED" err) }, Cmd.none )

        GotTrackers result ->
            case result of
                Ok ts ->
                    -- m59: no tracker picker anymore - searches always go
                    -- to ALL enabled indexers, so nothing is pre-selected
                    ( { model | trackers = ts, activeTracker = Nothing, needsAuth = False }, Cmd.none )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( model, Cmd.none )

        SetReqQuery q ->
            -- m97: typing in Discover searches TMDB live after a short pause.
            -- Reset any picked-card state so the new results replace the old
            -- card/series/release view.
            ( { model
                | reqQuery = q
                , reqLiveSearchAcc =
                    if String.isEmpty (String.trim q) then
                        Nothing

                    else
                        Just 0
                , reqSearchPending = Nothing
                , reqSearching = False
                , reqCreating = False
                , reqIndexerErrors = []
                , reqNotice = Nothing
                , releases = []
                , discoverShow = Nothing
                , reqTmdbId = Nothing
                , reqYear = Nothing
                , reqSeason = Nothing
                , reqEpisode = Nothing
                , reqKind = Nothing
                , seriesDetail = Nothing
                , seriesSeason = Nothing
                , searchMovies = []
                , searchShows = []
              }
            , Cmd.none
            )

        SearchReleases ->
            -- m59: Search shows TMDB result cards for the query (not the
            -- torrent list yet); clicking a card runs the indexer search.
            -- m97: an explicit Search (button/Enter) runs immediately and
            -- cancels the pending debounce so no duplicate request is sent.
            ( { model
                | reqSearching = True
                , reqNotice = Nothing
                , releases = []
                , reqIndexerErrors = []
                , reqTmdbId = Nothing
                , reqYear = Nothing
                , reqSeason = Nothing
                , reqEpisode = Nothing
                , reqKind = Nothing
                , reqLiveSearchAcc = Nothing
                , reqSearchPending = Just model.reqQuery
              }
            , Api.fetchDiscoverSearch model.token model.reqQuery (GotDiscoverSearch model.reqQuery)
            )

        PickPopular item ->
            -- m26/m59: picking a card (popular or search result) fills the
            -- query and searches ALL enabled indexers for it.
            -- m66: search with the display (English) name AND the TMDB
            -- original title, so original-language releases (e.g. Spanish
            -- "El laberinto del fauno" for Pan's Labyrinth) are found too
            let
                model2 =
                    { model
                        | reqQuery = item.name
                        , reqTmdbId = String.toInt item.id
                        , reqYear = item.year
                        , reqSeason = Nothing
                        , reqEpisode = Nothing
                        , reqKind = Just "movie"
                        , reqSearching = True
                        , reqNotice = Nothing
                        , reqIndexerErrors = []
                        , searchMovies = []
                        , searchShows = []
                        , reqLiveSearchAcc = Nothing
                        , reqSearchPending = Nothing
                    }
            in
            ( model2, searchIndexersCmd model2 (searchQueries item.year item.name item.originalName) )

        PickShow item ->
            -- m60: a SHOW card in Discover opens the series picker
            -- (season box + episode rows with DOWNLOAD buttons) instead of
            -- a flat list of every episode torrent
            ( { model
                | discoverShow = Just item
                , reqTmdbId = String.toInt item.id
                , reqYear = item.year
                , reqSeason = Nothing
                , reqEpisode = Nothing
                , reqKind = Just "tv"
                , seriesDetail = Nothing
                , seriesSeason = Nothing
                , releases = []
                , searchMovies = []
                , searchShows = []
                , reqSearching = True
                , reqNotice = Nothing
                , reqIndexerErrors = []
                , reqLiveSearchAcc = Nothing
                , reqSearchPending = Nothing
              }
            , Api.fetchSeriesSearch model.token item.name GotSeriesSearch
            )

        BackToDiscoverCards ->
            ( { model
                | discoverShow = Nothing
                , reqTmdbId = Nothing
                , reqYear = Nothing
                , reqSeason = Nothing
                , reqEpisode = Nothing
                , reqKind = Nothing
                , seriesDetail = Nothing
                , seriesSeason = Nothing
                , releases = []
                , reqIndexerErrors = []
                , searchMovies = []
                , searchShows = []
                , reqLiveSearchAcc = Nothing
                , reqSearchPending = Nothing
              }
            , Cmd.none
            )

        BackToDiscoverEpisodes ->
            ( { model | releases = [], reqIndexerErrors = [] }, Cmd.none )

        DownloadEpisode seriesName season ep ->
            -- m60: search all indexers for one episode (torznab season/ep).
            -- m66: also search with the show's original title (when the
            -- picked Discover card carried one) so original-language
            -- episode releases match too
            let
                q =
                    seriesName ++ " S" ++ pad2 season ++ "E" ++ pad2 ep

                qs =
                    List.map (\base -> base ++ " S" ++ pad2 season ++ "E" ++ pad2 ep)
                        (searchQueries (model.discoverShow |> Maybe.andThen .year) seriesName (model.discoverShow |> Maybe.andThen .originalName))

                model2 =
                    { model
                        | reqQuery = q
                        , reqTmdbId = model.discoverShow |> Maybe.andThen (String.toInt << .id)
                        , reqYear = model.discoverShow |> Maybe.andThen .year
                        , reqSeason = Just season
                        , reqEpisode = Just ep
                        , reqKind = Just "tv"
                        , releases = []
                        , reqSearching = True
                        , reqNotice = Nothing
                        , reqIndexerErrors = []
                        , reqLiveSearchAcc = Nothing
                        , reqSearchPending = Nothing
                    }
            in
            ( model2, Api.searchIndexersTv model.token qs season (Just ep) (GotReleases q) )

        DownloadSeason seriesName season ->
            -- m60: season-pack search (no ep param); m66: original title too
            let
                q =
                    seriesName ++ " S" ++ pad2 season

                qs =
                    List.map (\base -> base ++ " S" ++ pad2 season)
                        (searchQueries (model.discoverShow |> Maybe.andThen .year) seriesName (model.discoverShow |> Maybe.andThen .originalName))

                model2 =
                    { model
                        | reqQuery = q
                        , reqTmdbId = model.discoverShow |> Maybe.andThen (String.toInt << .id)
                        , reqYear = model.discoverShow |> Maybe.andThen .year
                        , reqSeason = Just season
                        , reqEpisode = Nothing
                        , reqKind = Just "tv"
                        , releases = []
                        , reqSearching = True
                        , reqNotice = Nothing
                        , reqIndexerErrors = []
                        , reqLiveSearchAcc = Nothing
                        , reqSearchPending = Nothing
                    }
            in
            ( model2, Api.searchIndexersTv model.token qs season Nothing (GotReleases q) )

        GotDiscoverPopular result ->
            case result of
                Ok ( movies, shows ) ->
                    ( { model | popularMovies = movies, popularShows = shows, needsAuth = False }, Cmd.none )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( model, Cmd.none )

        -- m59: Search now fetches TMDB cards; clicking a card (PickPopular)
        -- runs the indexer search and shows the torrent list
        GotDiscoverSearch query result ->
            -- m107: a slow response from an older query must not overwrite
            -- the current search results -- compare the carried query
            -- against the current one and discard if stale.
            if query /= model.reqQuery then
                ( model, Cmd.none )

            else
                case result of
                    Ok ( movies, shows ) ->
                        ( { model
                            | searchMovies = movies
                            , searchShows = shows
                            , reqSearching = False
                            , reqSearchPending = Nothing
                            , needsAuth = False
                          }
                        , Cmd.none
                        )

                    Err err ->
                        if isUnauthorized err then
                            ( { model | needsAuth = True, reqSearchPending = Nothing, reqSearching = False }, Cmd.none )

                        else
                            ( { model | reqSearching = False, reqSearchPending = Nothing }, Cmd.none )

        GotReleases query result ->
            -- m107: discard stale responses from an older query
            if query /= model.reqQuery then
                ( model, Cmd.none )

            else
                case result of
                    Ok searchResults ->
                        ( { model
                            | releases = searchResults.releases
                            , reqIndexerErrors = searchResults.errors
                            , reqSearching = False
                          }
                        , Cmd.none
                        )

                    Err err ->
                        if isUnauthorized err then
                            ( { model | needsAuth = True, reqSearching = False }, Cmd.none )

                        else
                            ( { model
                                | releases = []
                                , reqIndexerErrors = []
                                , reqSearching = False
                                , reqNotice = Just (requestErrorNotice "SEARCH FAILED" err)
                              }
                            , Cmd.none
                            )

        CreateRelease rel ->
            let
                payload =
                    { title = rel.title
                    , year = model.reqYear
                    , tmdbId = model.reqTmdbId
                    , season = model.reqSeason
                    , episode = model.reqEpisode
                    , mediaType = Maybe.withDefault "movie" model.reqKind |> Just
                    , trackerId =
                        -- m28: prefer the release's own IndexerId (works when
                        -- ALL TRACKERS is selected); fall back to the picker
                        if String.isEmpty rel.trackerId then
                            model.activeTracker

                        else
                            Just rel.trackerId
                    , release = Just rel.title
                    , sizeBytes = rel.sizeBytes
                    , magnet = rel.magnet
                    , downloadUrl = rel.downloadUrl
                    , seeders = rel.seeders
                    }
            in
            ( { model | reqCreating = True, reqNotice = Nothing }
            , Api.createRequest model.token payload GotCreateRequest
            )

        GotCreateRequest code result ->
            case result of
                Ok _ ->
                    ( { model | reqNotice = Just "REQUESTED", reqCreating = False, requestsTab = Mine }
                    , Api.fetchRequests model.token GotRequests
                    )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True, reqCreating = False }, Cmd.none )

                    else
                        let
                            -- m107: show the server's actual rejection reason
                            -- when available (carried in Http.BadBody by
                            -- Api.entryResultOf), not a hardcoded guess.
                            notice =
                                case err of
                                    Http.BadStatus 409 ->
                                        "ALREADY IN PROGRESS"

                                    Http.BadBody serverMsg ->
                                        if String.contains "seeder" (String.toLower serverMsg) then
                                            "REJECTED: " ++ String.toUpper serverMsg

                                        else
                                            "REQUEST REJECTED: " ++ String.toUpper serverMsg

                                    Http.BadStatus _ ->
                                        "REQUEST REJECTED"

                                    Http.Timeout ->
                                        "REQUEST TIMED OUT"

                                    Http.NetworkError ->
                                        "SERVER UNREACHABLE"

                                    _ ->
                                        "REQUEST FAILED"
                        in
                        ( { model | reqNotice = Just notice, reqCreating = False }
                        , Api.fetchRequests model.token GotRequests
                        )

        ClearReqNotice ->
            ( { model | reqNotice = Nothing }, Cmd.none )

        ScrollRow rowId delta ->
            ( model, Ports.scrollRow { rowId = rowId, delta = delta } )

        Tick delta ->
            let
                -- m97: live Discover search shares the animation-frame Tick
                -- with the /Requests poll. It only runs on Discover with a
                -- nonblank query and no picked card/release view in front.
                liveSearchReady =
                    model.screen == Requests
                        && model.requestsTab == Discover
                        && not (String.isEmpty (String.trim model.reqQuery))
                        && List.isEmpty model.releases
                        && model.discoverShow == Nothing

                fireLiveSearch =
                    liveSearchReady
                        && model.reqSearchPending == Nothing
                        && (Maybe.map (\acc -> acc + delta >= 350) model.reqLiveSearchAcc
                                |> Maybe.withDefault False
                           )

                liveAcc1 =
                    if fireLiveSearch then
                        Nothing

                    else if liveSearchReady then
                        Maybe.map (\acc -> acc + delta) model.reqLiveSearchAcc

                    else
                        Nothing

                liveSearchCmd =
                    if fireLiveSearch then
                        Api.fetchDiscoverSearch model.token model.reqQuery (GotDiscoverSearch model.reqQuery)

                    else
                        Cmd.none

                isPlayingVideo =
                    model.screen == Player && not model.videoState.paused

                newIdleTime =
                    if isPlayingVideo then
                        model.idleTime + delta

                    else
                        0

                newControlsVisible =
                    if not isPlayingVideo then
                        True

                    else if newIdleTime > idleHideThreshold then
                        False

                    else
                        model.controlsVisible

                -- m37: poll /Requests every ~5s while on the Requests tab so
                -- live Deluge progress bars update (skip while an action is
                -- in flight)
                onRequests =
                    model.screen == Requests

                acc0 =
                    if onRequests then
                        model.reqPollAcc + delta

                    else
                        0

                ( acc1, pollCmd ) =
                    if onRequests && acc0 >= 5000 && not model.reqSearching && not model.reqCreating then
                        ( 0, Api.fetchRequests model.token GotRequests )

                    else
                        ( acc0, Cmd.none )

                -- Phase 6: poll torrents + connection status every ~5s while on
                -- the Torrents page (pause while a mutation is in flight).
                onTorrents =
                    model.screen == Torrents

                torrentAcc0 =
                    if onTorrents then
                        model.torrentPollAcc + delta

                    else
                        0

                ( torrentAcc1, torrentPollCmd ) =
                    if
                        onTorrents
                            && torrentAcc0 >= 5000
                            && model.torrentActionId
                            == Nothing
                            && not model.torrentAdding
                    then
                        ( 0
                        , Cmd.batch
                            [ Api.fetchTorrents model.token GotTorrents
                            , Api.fetchTorrentStatus model.token GotTorrentStatus
                            ]
                        )

                    else
                        ( torrentAcc0, Cmd.none )
            in
            ( { model
                | time = model.time + delta * 0.001
                , idleTime = newIdleTime
                , controlsVisible = newControlsVisible
                , reqPollAcc = acc1
                , torrentPollAcc = torrentAcc1
                , reqLiveSearchAcc = liveAcc1
                , reqSearching =
                    if fireLiveSearch then
                        True

                    else
                        model.reqSearching
                , reqSearchPending =
                    if fireLiveSearch then
                        Just model.reqQuery

                    else
                        model.reqSearchPending
              }
            , Cmd.batch [ pollCmd, liveSearchCmd, torrentPollCmd ]
            )

        GotViewport vp ->
            ( { model | resolution = { width = vp.viewport.width, height = vp.viewport.height } }
            , Cmd.none
            )

        WindowResized w h ->
            ( { model | resolution = { width = toFloat w, height = toFloat h } }, Cmd.none )

        GotLibrary result ->
            case result of
                Ok items ->
                    ( { model | library = items, libraryError = Nothing, needsAuth = False }, Cmd.none )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( { model | libraryError = Just (httpErrorToString err) }, Cmd.none )

        GotContinueWatching result ->
            case result of
                Ok items ->
                    ( { model | continueWatching = items, needsAuth = False }, Cmd.none )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( model, Cmd.none )

        GotPopular result ->
            case result of
                Ok items ->
                    ( { model | popular = items, needsAuth = False }, Cmd.none )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( model, Cmd.none )

        GotNew result ->
            case result of
                Ok items ->
                    ( { model | newItems = items, needsAuth = False }, Cmd.none )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( model, Cmd.none )

        GotStoredToken _ ->
            -- m111 (CWE-922): the token is no longer persisted in
            -- localStorage, so the port value is always "". The HttpOnly
            -- fms_session cookie set at login carries the session across
            -- reloads and the server accepts it on every route -- resolve
            -- the session user through the cookie instead: fetchMe with no
            -- header token (the browser attaches the cookie automatically).
            -- This keeps the m87 behaviour (user name + admin-only UI
            -- survive reloads) with no script-readable token storage. The
            -- init fetches (Types.init, also cookie-only) already loaded
            -- the data and set needsAuth.
            ( model, Api.fetchMe Nothing GotMe )

        GotMe result ->
            case result of
                Ok me ->
                    ( { model | authUser = Just { name = me.userName, isAdmin = me.isAdmin } }, Cmd.none )

                Err err ->
                    if isUnauthorized err && model.token /= Nothing then
                        -- a presented header token was rejected server-side:
                        -- drop back to the login screen
                        ( { model | token = Nothing, authUser = Nothing, needsAuth = True }, Ports.storeToken "" )

                    else
                        -- m111: a 401 from the cookie-only startup probe (no
                        -- header token presented) just means "no valid
                        -- session cookie". In strict mode the init fetches
                        -- already switched to the login screen on their own
                        -- 401s; in open mode anonymous access is
                        -- legitimate. Leave needsAuth alone either way.
                        ( model, Cmd.none )

        SetLoginUser v ->
            ( { model | loginUser = v }, Cmd.none )

        SetLoginPass v ->
            ( { model | loginPass = v }, Cmd.none )

        SubmitLogin ->
            ( { model | loginError = Nothing }, Api.fetchAuth model.loginUser model.loginPass GotAuth )

        GotAuth result ->
            case result of
                Ok r ->
                    ( { model
                        | token = Just r.token
                        , authUser = Just { name = r.userName, isAdmin = r.isAdmin }
                        , needsAuth = False
                        , loginError = Nothing
                        , loginPass = ""
                      }
                    , Cmd.batch [ Ports.storeToken r.token, fetchAll (Just r.token) ]
                    )

                Err err ->
                    ( { model | loginError = Just (if isUnauthorized err then "INVALID CREDENTIALS" else "SERVER UNREACHABLE") }
                    , Cmd.none
                    )

        SignOut ->
            ( { model
                | token = Nothing
                , authUser = Nothing
                , needsAuth = True
                , loginError = Nothing
                , library = []
                , continueWatching = []
                , popular = []
                , newItems = []
                , searchMovies = []
                , searchShows = []
                , discoverShow = Nothing
                , seriesDetail = Nothing
                , myRequests = []
                , trackers = []
                , releases = []
                , activeTracker = Nothing
                , reqNotice = Nothing
                , reqSearching = False
                , reqCreating = False
                , reqIndexerErrors = []
                , torrents = []
                , torrentsError = Nothing
                , torrentStatus = Nothing
                , torrentMagnet = ""
                , torrentNotice = Nothing
                , torrentAdding = False
                , torrentActionId = Nothing
                , torrentPollAcc = 0
              }
            , Cmd.batch
                -- m93: revoke the session server-side (HttpOnly cookie cannot
                -- be cleared from JS) AND drop the local token
                [ Api.logout model.token LogoutDone
                , Ports.storeToken ""
                ]
            )

        LogoutDone ->
            ( model, Cmd.none )

        GotUnauthorized ->
            ( { model | needsAuth = True }, Cmd.none )

        VideoTogglePlay ->
            ( model
            , Ports.videoCommand
                { action =
                    if model.videoState.paused then
                        "play"

                    else
                        "pause"
                , value = 0
                }
            )

        VideoSeekTo fraction ->
            ( model
            , Ports.videoCommand { action = "seek", value = fraction * model.videoState.duration }
            )

        VideoSkip delta ->
            ( model, Ports.videoCommand { action = "skip", value = delta } )

        VideoToggleMute ->
            ( model, Ports.videoCommand { action = "mute", value = 0 } )

        VideoSetVolume vol ->
            ( model, Ports.videoCommand { action = "volume", value = clamp 0 1 vol } )

        VideoWheelVolume delta ->
            ( model
            , Ports.videoCommand
                { action = "volume", value = clamp 0 1 (model.videoState.volume + delta) }
            )

        VideoFullscreen ->
            ( model, Ports.videoCommand { action = "fullscreen", value = 0 } )

        VideoEnded itemId ->
            -- Ignore stale and duplicate ended events; only the first
            -- matching event for a playback advances.
            if model.endedHandled then
                ( model, Cmd.none )

            else
                case nowPlayingItem model of
                    Just item ->
                        if item.id == itemId then
                            update PlayNextEpisode { model | endedHandled = True }

                        else
                            ( model, Cmd.none )

                    Nothing ->
                        ( model, Cmd.none )

        GotVideoStatus status ->
            -- m86: when the server probed a real duration, it wins over the
            -- browser's <video> duration (which is 0/unknown for chunked
            -- direct-play and grows segment-by-segment for in-progress HLS),
            -- so the bar, clock and next-episode timing are always correct.
            let
                withRealDur =
                    case model.playDuration of
                        Just d ->
                            { status | duration = d }

                        Nothing ->
                            status
            in
            ( { model | videoState = withRealDur }, Cmd.none )

        PlayerActivity ->
            ( { model | idleTime = 0, controlsVisible = True }, Cmd.none )

        NoOp ->
            ( model, Cmd.none )

        -- Phase 6: torrent management --------------------------------------
        GotTorrents result ->
            case result of
                Ok page ->
                    ( { model
                        | torrents = page.torrents
                        , torrentsError = page.downloaderError
                        , needsAuth = False
                      }
                    , Cmd.none
                    )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( { model | torrentsError = Just (torrentErrorText "FETCH FAILED" err) }, Cmd.none )

        GotTorrentStatus result ->
            case result of
                Ok status ->
                    ( { model | torrentStatus = Just status, needsAuth = False }, Cmd.none )

                Err err ->
                    if isUnauthorized err then
                        ( { model | needsAuth = True }, Cmd.none )

                    else
                        ( { model
                            | torrentStatus =
                                Just
                                    { ok = False
                                    , connected = False
                                    , error = Just (torrentErrorText "STATUS FAILED" err)
                                    , version = Nothing
                                    }
                          }
                        , Cmd.none
                        )

        SetTorrentMagnet magnet ->
            ( { model | torrentMagnet = magnet }, Cmd.none )

        AddTorrentMagnet ->
            let
                magnet =
                    String.trim model.torrentMagnet
            in
            if model.torrentAdding then
                ( model, Cmd.none )

            else if String.isEmpty magnet then
                ( { model | torrentNotice = Just "PASTE A MAGNET LINK FIRST" }, Cmd.none )

            else
                ( { model | torrentAdding = True, torrentNotice = Nothing, torrentsError = Nothing }
                , Api.addTorrentMagnet model.token magnet "" GotAddTorrent
                )

        GotAddTorrent result ->
            case result of
                Ok _ ->
                    ( { model | torrentAdding = False, torrentMagnet = "", torrentNotice = Just "TORRENT ADDED" }
                    , torrentRefresh model.token
                    )

                Err err ->
                    if isUnauthorized err then
                        ( { model | torrentAdding = False, needsAuth = True }, Cmd.none )

                    else
                        ( { model | torrentAdding = False, torrentNotice = Just (torrentErrorText "ADD FAILED" err) }
                        , Cmd.none
                        )

        PauseTorrent id ->
            startTorrentAction model id "PAUSED" (Api.pauseTorrent model.token id)

        ResumeTorrent id ->
            startTorrentAction model id "RESUMED" (Api.resumeTorrent model.token id)

        ReannounceTorrent id ->
            startTorrentAction model id "REANNOUNCED" (Api.reannounceTorrent model.token id)

        RemoveTorrent id deleteData ->
            startTorrentAction model
                id
                (if deleteData then
                    "REMOVED WITH DATA"

                 else
                    "REMOVED"
                )
                (Api.removeTorrent model.token id deleteData)

        GotTorrentAction _ label result ->
            case result of
                Ok () ->
                    ( { model | torrentActionId = Nothing, torrentNotice = Just label }
                    , torrentRefresh model.token
                    )

                Err err ->
                    if isUnauthorized err then
                        ( { model | torrentActionId = Nothing, needsAuth = True }, Cmd.none )

                    else
                        ( { model | torrentActionId = Nothing, torrentNotice = Just (torrentErrorText ("ACTION FAILED: " ++ label) err) }
                        , torrentRefresh model.token
                        )

        ClearTorrentNotice ->
            ( { model | torrentNotice = Nothing }, Cmd.none )


{-| Milliseconds of no mouse activity, while playing, before the player
controls fade out.
-}
idleHideThreshold : Float
idleHideThreshold =
    3000


{-| Updates the local continue-watching list from the video's own current
state, instead of waiting on a round trip to the server. Without this, a
fresh seek right before leaving the player wouldn't be reflected until
the next `/continuewatching` fetch (which doesn't happen again on its
own), so re-opening the same item would silently resume from the old,
stale position.
-}
upsertContinueWatching : Api.Item -> VideoState -> List Api.ContinueItem -> List Api.ContinueItem
upsertContinueWatching item videoState existing =
    let
        withoutItem =
            List.filter (\c -> c.id /= item.id) existing
    in
    if videoState.duration <= 0 then
        existing

    else
        let
            percent =
                round (100 * videoState.currentTime / videoState.duration)
        in
        if percent > 2 && percent < 95 then
            { id = item.id, title = item.title, size = item.size, mime = item.mime, progress = percent, displayTitle = item.displayTitle, itemType = item.itemType, seriesName = item.seriesName, itemSeason = item.itemSeason, itemEpisode = item.itemEpisode, path = item.path }
                :: withoutItem

        else
            withoutItem


{-| m54: the season to preselect on the series page: the first season that
has a downloaded episode, else the first season. -}
pad2 : Int -> String
pad2 n =
    if n < 10 then
        "0" ++ String.fromInt n

    else
        String.fromInt n


defaultSeriesSeason : List Api.SeriesSeason -> Maybe Int
defaultSeriesSeason seasons =
    case List.head (List.filter (\s -> List.any .downloaded s.episodes) seasons) of
        Just s ->
            Just s.seasonNumber

        Nothing ->
            List.head seasons |> Maybe.map .seasonNumber


{-| True when the server rejected the request for a missing/invalid token
(status 401): the UI then switches to the login screen. -}
isUnauthorized : Http.Error -> Bool
isUnauthorized err =
    case err of
        Http.BadStatus code ->
            code == 401

        _ ->
            False


{-| Phase 6: start one torrent mutation if none is in flight. -}
startTorrentAction : Model -> String -> String -> ((Result Http.Error () -> Msg) -> Cmd Msg) -> ( Model, Cmd Msg )
startTorrentAction model id label action =
    if model.torrentActionId /= Nothing then
        ( model, Cmd.none )

    else
        ( { model | torrentActionId = Just id, torrentNotice = Nothing }
        , action (GotTorrentAction id label)
        )


{-| Phase 6: re-fetch the torrent list and connection status. -}
torrentRefresh : Maybe String -> Cmd Msg
torrentRefresh token =
    Cmd.batch
        [ Api.fetchTorrents token GotTorrents
        , Api.fetchTorrentStatus token GotTorrentStatus
        ]


{-| Phase 6: human-readable error for a failed torrent API call. -}
torrentErrorText : String -> Http.Error -> String
torrentErrorText prefix err =
    case err of
        Http.BadStatus 401 ->
            prefix ++ ": UNAUTHORIZED"

        Http.BadStatus 403 ->
            prefix ++ ": ADMIN ONLY"

        Http.BadStatus 404 ->
            prefix ++ ": TORRENT NOT FOUND"

        Http.BadBody msg ->
            prefix ++ ": " ++ String.toUpper (String.trim msg)

        _ ->
            requestErrorNotice prefix err


{-| Re-fetch every data feed with the given token. -}
fetchAll : Maybe String -> Cmd Msg
fetchAll token =
    Cmd.batch
        [ Api.fetchLibrary token GotLibrary
        , Api.fetchContinueWatching token GotContinueWatching
        , Api.fetchPopular token GotPopular
        , Api.fetchNew token GotNew
        , fetchRequestsData token
        ]


{-| Re-fetch the requests queue, the tracker list and the TMDB popular
sections (m20a/m20b/m26). -}
fetchRequestsData : Maybe String -> Cmd Msg
fetchRequestsData token =
    Cmd.batch
        [ Api.fetchRequests token GotRequests
        , Api.fetchTrackers token GotTrackers
        , Api.fetchDiscoverPopular token GotDiscoverPopular
        ]


{-| m59: the indexer search command - always searches ALL enabled
indexers server-side (the tracker dropdown was removed). m66: takes the
list of queries (English name + original title) sent as repeated q
params; the server merges the results. -}
searchIndexersCmd : Model -> List String -> Cmd Msg
searchIndexersCmd model queries =
    Api.searchIndexers model.token Nothing queries (GotReleases model.reqQuery)


{-| m66: the indexer queries for a title: the display (usually English)
name plus the TMDB original title when it exists and differs -- so
torrent searches also cover the original language (Pan's Labyrinth ->
"El laberinto del fauno"). -}
searchQueries : Maybe Int -> String -> Maybe String -> List String
searchQueries mYear name mOriginal =
    let
        addYear base =
            case mYear of
                Just year ->
                    let
                        yearStr =
                            String.fromInt year
                    in
                    if String.contains yearStr base then
                        base

                    else
                        base ++ " " ++ yearStr

                Nothing ->
                    base
    in
    case mOriginal of
        Just orig ->
            if String.isEmpty orig || String.toLower orig == String.toLower name then
                [ addYear name ]

            else
                [ addYear name, addYear orig ]

        Nothing ->
            [ addYear name ]


httpErrorToString : Http.Error -> String
httpErrorToString err =
    case err of
        Http.BadUrl url ->
            "bad url: " ++ url

        Http.Timeout ->
            "request timed out"

        Http.NetworkError ->
            "network error (is the media server running?)"

        Http.BadStatus code ->
            "server returned " ++ String.fromInt code

        Http.BadBody body ->
            "unexpected response: " ++ body


{-| m107: user-facing notice for a failed request-related fetch, distinguishing
network errors (server unreachable), timeouts, and HTTP error statuses. -}
requestErrorNotice : String -> Http.Error -> String
requestErrorNotice prefix err =
    case err of
        Http.NetworkError ->
            "SERVER UNREACHABLE"

        Http.Timeout ->
            "REQUEST TIMED OUT"

        Http.BadStatus code ->
            prefix ++ ": SERVER ERROR " ++ String.fromInt code

        Http.BadBody _ ->
            prefix ++ ": BAD RESPONSE"

        Http.BadUrl _ ->
            prefix ++ ": BAD URL"



{-| m74: the item currently in the real player, if any. -}
nowPlayingItem : Types.Model -> Maybe Api.Item
nowPlayingItem model =
    case model.nowPlaying of
        Types.RealPlaying item ->
            Just item

        _ ->
            Nothing


{-| m74: is this library item an episode? -}
isEpisodeItem : Api.Item -> Bool
isEpisodeItem item =
    String.toLower item.itemType == "episode"


{-| m74: does the loaded series detail belong to this episode's series? -}
seriesDetailMatches : Types.Model -> Api.Item -> Bool
seriesDetailMatches model item =
    case ( model.seriesDetail, item.seriesName ) of
        ( Just detail, Just sn ) ->
            String.toLower (Maybe.withDefault "" detail.name) == String.toLower sn

        _ ->
            False
