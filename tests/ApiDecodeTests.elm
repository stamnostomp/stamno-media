module ApiDecodeTests exposing (suite)

{-| m28: decoder tests for the /Indexers/Search envelope
{Results, Errors} with IndexerId fields, plus the legacy bare
TrackerId shape from /Trackers/:id/Search. -}

import Api
import Debug
import Expect
import Json.Decode as Decode
import Test exposing (Test, describe, test)


envelopeSample : String
envelopeSample =
    """{"Results":[{"Title":"Loop Movie 2020 1080p","SizeBytes":2000000000,"Seeders":9,"IndexerId":"seed","IndexerName":"mock","ReleaseId":"abc","DownloadUrl":"/Indexers/seed/Download?r=abc","Magnet":null},{"Title":"Loop Movie 2020 2160p","SizeBytes":null,"Seeders":null,"IndexerId":"seed","DownloadUrl":null,"Magnet":"magnet:?xt=urn:btih:zz"}],"Errors":{"other":"not logged in (cookie missing/expired)"}}"""


legacyTrackerSample : String
legacyTrackerSample =
    """[{"Title":"Old Release","SizeBytes":123,"Seeders":4,"TrackerId":"jackett","DownloadUrl":"http://j/dl/1.torrent","Magnet":null}]"""


suite : Test
suite =
    describe "Api decoders (m28)"
        [ test "searchResultsDecoder reads the {Results, Errors} envelope" <|
            \_ ->
                case Decode.decodeString Api.searchResultsDecoder envelopeSample of
                    Ok results ->
                        Expect.all
                            [ \r -> Expect.equal (List.length r.releases) 2
                            , \r -> Expect.equal (List.map .title r.releases) [ "Loop Movie 2020 1080p", "Loop Movie 2020 2160p" ]
                            , \r -> Expect.equal (List.map .trackerId r.releases) [ "seed", "seed" ]
                            , \r -> Expect.equal (List.map .sizeBytes r.releases) [ Just 2000000000, Nothing ]
                            , \r -> Expect.equal (List.map .seeders r.releases) [ Just 9, Nothing ]
                            , \r -> Expect.equal (List.map .magnet r.releases) [ Nothing, Just "magnet:?xt=urn:btih:zz" ]
                            , \r -> Expect.equal (List.map .downloadUrl r.releases) [ Just "/Indexers/seed/Download?r=abc", Nothing ]
                            , \r -> Expect.equal r.errors [ ( "other", "not logged in (cookie missing/expired)" ) ]
                            ]
                            results

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        , test "releaseDecoder falls back to TrackerId (legacy /Trackers/:id/Search)" <|
            \_ ->
                case Decode.decodeString (Decode.list Api.releaseDecoder) legacyTrackerSample of
                    Ok releases ->
                        Expect.all
                            [ \rs -> Expect.equal (List.length rs) 1
                            , \rs -> Expect.equal (List.map .trackerId rs) [ "jackett" ]
                            , \rs -> Expect.equal (List.map .downloadUrl rs) [ Just "http://j/dl/1.torrent" ]
                            ]
                            releases

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        , test "releaseDecoder rejects an item with neither IndexerId nor TrackerId" <|
            \_ ->
                Decode.decodeString Api.releaseDecoder """{"Title":"NoId"}"""
                    |> Result.toMaybe
                    |> Expect.equal Nothing
        , test "m66 discoverItemDecoder reads OriginalName + OriginalLanguage" <|
            \_ ->
                case Decode.decodeString Api.discoverItemDecoder
                    """{"Id":"680","Name":"Pan's Labyrinth","OriginalName":"El laberinto del fauno","OriginalLanguage":"es","Type":"Movie","ProductionYear":2006,"Overview":"...","VoteAverage":8.3,"PosterUrl":"/p.jpg"}""" of
                    Ok item ->
                        Expect.all
                            [ \x -> Expect.equal x.id "680"
                            , \x -> Expect.equal x.name "Pan's Labyrinth"
                            , \x -> Expect.equal x.originalName (Just "El laberinto del fauno")
                            , \x -> Expect.equal x.originalLanguage (Just "es")
                            , \x -> Expect.equal x.mediaType "Movie"
                            , \x -> Expect.equal x.year (Just 2006)
                            , \x -> Expect.equal x.vote (Just 8.3)
                            , \x -> Expect.equal x.posterUrl (Just "/p.jpg")
                            ]
                            item

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        , test "m77 itemDecoder reads path (lowercase) and displayTitle falls back to the file title" <|
            \() ->
                case Decode.decodeString Api.itemDecoder "{\"id\":\"4\",\"title\":\"Shrek.2001.1080p\",\"size\":1,\"mime\":\"video/x-matroska\",\"path\":\"/lib/Shrek.2001.1080p.BluRay.x265-LAMA.mkv\"}" of
                    Ok item ->
                        Expect.all
                            [ \i -> Expect.equal "4" i.id
                            , \i -> Expect.equal "/lib/Shrek.2001.1080p.BluRay.x265-LAMA.mkv" i.path
                            , \i -> Expect.equal "Shrek.2001.1080p" i.displayTitle
                            ]
                            item

                    Err _ ->
                        Expect.fail "itemDecoder should parse path"
        , test "m77 itemDecoder with displayTitle uses the pretty name (player shows this, not the file)" <|
            \() ->
                case Decode.decodeString Api.itemDecoder "{\"id\":\"4\",\"title\":\"Shrek.2001.1080p\",\"size\":1,\"mime\":\"video/x-matroska\",\"displayTitle\":\"Shrek\",\"path\":\"/lib/Shrek.mkv\"}" of
                    Ok item ->
                        Expect.equal "Shrek" item.displayTitle

                    Err _ ->
                        Expect.fail "itemDecoder should parse displayTitle"
        , test "m66 discoverItemDecoder tolerates missing OriginalName/OriginalLanguage (old server)" <|
            \_ ->
                case Decode.decodeString Api.discoverItemDecoder
                    """{"Id":"550","Name":"Fight Club","Type":"Movie","ProductionYear":1999,"Overview":null,"VoteAverage":8.4,"PosterUrl":null}""" of
                    Ok item ->
                        Expect.all
                            [ \x -> Expect.equal x.originalName Nothing
                            , \x -> Expect.equal x.originalLanguage Nothing
                            ]
                            item

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        , test "m66 qParams emits one repeated q param per query, percent-encoded" <|
            \_ ->
                Expect.equal
                    (Api.qParams [ "Pan's Labyrinth", "El laberinto del fauno" ])
                    "q=Pan's%20Labyrinth&q=El%20laberinto%20del%20fauno"
        , test "m66 qParams single query has no separator" <|
            \_ ->
                Expect.equal (Api.qParams [ "Shrek" ]) "q=Shrek"
        , test "m34 itemMetadataDecoder: full metadata object (lowercase keys)" <|
            \_ ->
                case Decode.decodeString Api.itemMetadataDecoder
                    """{"title":"Shrek","overview":"An ogre.","year":2001,"rating":8.1,"genres":["Animation","Comedy"],"providerIds":{"Tmdb":808}}""" of
                    Ok m ->
                        Expect.all
                            [ \x -> Expect.equal x.title (Just "Shrek")
                            , \x -> Expect.equal x.overview (Just "An ogre.")
                            , \x -> Expect.equal x.year (Just 2001)
                            , \x -> Expect.equal x.rating (Just 8.1)
                            , \x -> Expect.equal x.genres [ "Animation", "Comedy" ]
                            ]
                            m

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        , test "m34 itemMetadataDecoder: missing fields tolerated, envelope Metadata null -> Nothing" <|
            \_ ->
                case Decode.decodeString Api.itemMetadataDecoder """{"title":"Only Title"}""" of
                    Ok m ->
                        Expect.all
                            [ \_ -> Expect.equal m.title (Just "Only Title")
                            , \_ -> Expect.equal m.genres []
                            , \_ -> Expect.equal m.rating Nothing
                            ]
                            ()

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        , test "m34 metadata envelope: Metadata null decodes to the empty record (fetch default)" <|
            \_ ->
                case Decode.decodeString
                    (Decode.maybe (Decode.field "Metadata" Api.itemMetadataDecoder))
                    """{"Id":"1","Name":"x","Metadata":null}""" of
                    Ok (Just m) ->
                        Expect.all
                            [ \_ -> Expect.equal m.title Nothing
                            , \_ -> Expect.equal m.genres []
                            ]
                            ()

                    other ->
                        Expect.fail ("unexpected: " ++ Debug.toString other)
        , test "m47 seriesDetailDecoder: full /Series/:id/Episodes payload" <|
            \_ ->
                case Decode.decodeString Api.seriesDetailDecoder
                    """{"Id":"1942","Name":"Family Guy","Year":1999,"Overview":"A cartoon.","PosterUrl":"http://img/fg.jpg","Seasons":[{"SeasonNumber":25,"Name":"Season 25","Episodes":[{"EpisodeNumber":0,"Name":"Happy Hell-o-ween","Overview":"o0","AirDate":"2024-10-27","StillUrl":"http://img/s0.jpg","Downloaded":true},{"EpisodeNumber":1,"Name":"Ep One","Overview":null,"AirDate":null,"StillUrl":null,"Downloaded":false}]},{"SeasonNumber":0,"Name":"Specials","Episodes":[]}]}""" of
                    Ok d ->
                        Expect.all
                            [ \_ -> Expect.equal d.id "1942"
                            , \_ -> Expect.equal d.name (Just "Family Guy")
                            , \_ -> Expect.equal d.year (Just 1999)
                            , \_ -> Expect.equal d.posterUrl (Just "http://img/fg.jpg")
                            , \_ -> Expect.equal (List.map .seasonNumber d.seasons) [ 25, 0 ]
                            , \_ -> Expect.equal (List.map .episodeNumber (List.head d.seasons |> Maybe.map .episodes |> Maybe.withDefault [])) [ 0, 1 ]
                            , \_ -> Expect.equal (List.map .downloaded (List.concatMap .episodes d.seasons)) [ True, False ]
                            , \_ -> Expect.equal (List.map .name (List.concatMap .episodes d.seasons)) [ Just "Happy Hell-o-ween", Just "Ep One" ]
                            ]
                            ()

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        , test "m47 seriesHitDecoder: /Series/Search entry" <|
            \_ ->
                case Decode.decodeString Api.seriesHitDecoder
                    """{"Id":"1942","Name":"Family Guy","Type":"Series","ProductionYear":1999,"Overview":"A cartoon.","VoteAverage":8.9,"PosterUrl":"http://img/fg.jpg"}""" of
                    Ok h ->
                        Expect.all
                            [ \_ -> Expect.equal h.id "1942"
                            , \_ -> Expect.equal h.name "Family Guy"
                            , \_ -> Expect.equal h.year (Just 1999)
                            , \_ -> Expect.equal h.posterUrl (Just "http://img/fg.jpg")
                            ]
                            ()

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        , test "m47 seriesDetailDecoder: empty graceful payload (no key / TMDB down)" <|
            \_ ->
                case Decode.decodeString Api.seriesDetailDecoder
                    """{"Id":"1942","Name":null,"Year":null,"Overview":null,"PosterUrl":null,"Seasons":[]}""" of
                    Ok d ->
                        Expect.all
                            [ \_ -> Expect.equal d.name Nothing
                            , \_ -> Expect.equal d.seasons []
                            ]
                            ()

                    Err err ->
                        Expect.fail (Decode.errorToString err)
        , test "m81 episodeLabel: SxxEyy + name parsed from file title, release paren stripped" <|
            \_ ->
                let
                    ep =
                        Api.Item "10" "What We Do in the Shadows (2019) - S01E05 - Animal Control (1080p AMZN WEB-DL x265 Ghost).mkv" 754519978 "video/x-matroska" "What We Do in the Shadows" "Episode" (Just "What We Do in the Shadows") (Just 1) (Just 5) [] "" []
                in
                Expect.equal (Api.episodeLabel ep) (Just "S01E05 · Animal Control")
        , test "m81 episodeLabel: no SxxEyy token in title -> just the code" <|
            \_ ->
                let
                    ep =
                        Api.Item "11" "Some Episode File.mkv" 100 "video/x-matroska" "Some Show" "Episode" (Just "Some Show") (Just 2) (Just 3) [] "" []
                in
                Expect.equal (Api.episodeLabel ep) (Just "S02E03")
        , test "m81 episodeLabel: movie -> Nothing (falls back to displayTitle)" <|
            \_ ->
                let
                    mv =
                        Api.Item "1" "Shrek.2001.1080p.mp4" 100 "video/mp4" "Shrek" "Movie" Nothing Nothing Nothing [] "" []
                in
                Expect.equal (Api.episodeLabel mv) Nothing
        , describe "encodeCreateRequest produces Seeders field only when Just"
            [ test "encodeCreateRequest with seeders=Just 7 includes Seeders:7" <|
                \_ ->
                    let
                        payload =
                            { title = "Dune"
                            , year = Nothing
                            , tmdbId = Nothing
                            , season = Nothing
                            , episode = Nothing
                            , mediaType = Nothing
                            , trackerId = Nothing
                            , release = Nothing
                            , sizeBytes = Nothing
                            , magnet = Nothing
                            , downloadUrl = Nothing
                            , seeders = Just 7
                            }

                        encoded =
                            Api.encodeCreateRequest payload
                    in
                    case Decode.decodeValue (Decode.field "Seeders" Decode.int) encoded of
                        Ok 7 ->
                            Expect.pass

                        _ ->
                            Expect.fail "expected Seeders:7 in encoded payload"
            , test "encodeCreateRequest with seeders=Nothing omits Seeders key" <|
                \_ ->
                    let
                        payload =
                            { title = "Dune"
                            , year = Nothing
                            , tmdbId = Nothing
                            , season = Nothing
                            , episode = Nothing
                            , mediaType = Nothing
                            , trackerId = Nothing
                            , release = Nothing
                            , sizeBytes = Nothing
                            , magnet = Nothing
                            , downloadUrl = Nothing
                            , seeders = Nothing
                            }

                        encoded =
                            Api.encodeCreateRequest payload
                    in
                    case Decode.decodeValue (Decode.field "Seeders" Decode.int) encoded of
                        Err _ ->
                            Expect.pass

                        Ok _ ->
                            Expect.fail "Seeders key should be absent when seeders=Nothing"
            ]
        , test "m106 itemDecoder reads Versions (PascalCase) from item JSON" <|
            \() ->
                case Decode.decodeString Api.itemDecoder "{\"id\":\"123\",\"title\":\"Test\",\"size\":1000,\"mime\":\"video/mp4\",\"Versions\":[\"a/1080p.mkv\",\"a/2160p.mkv\"]}" of
                    Ok item ->
                        Expect.equal item.versions [ "a/1080p.mkv", "a/2160p.mkv" ]

                    Err _ ->
                        Expect.fail "itemDecoder should parse Versions"
        , test "m106 itemDecoder reads versions (lowercase) from item JSON" <|
            \() ->
                case Decode.decodeString Api.itemDecoder "{\"id\":\"123\",\"title\":\"Test\",\"size\":1000,\"mime\":\"video/mp4\",\"versions\":[\"a/1080p.mkv\",\"a/2160p.mkv\"]}" of
                    Ok item ->
                        Expect.equal item.versions [ "a/1080p.mkv", "a/2160p.mkv" ]

                    Err _ ->
                        Expect.fail "itemDecoder should parse versions"
        , test "m106 itemDecoder handles missing versions/Versions field -> []" <|
            \() ->
                case Decode.decodeString Api.itemDecoder "{\"id\":\"123\",\"title\":\"Test\",\"size\":1000,\"mime\":\"video/mp4\"}" of
                    Ok item ->
                        Expect.equal item.versions []

                    Err _ ->
                        Expect.fail "itemDecoder should default versions to []"
        ]
