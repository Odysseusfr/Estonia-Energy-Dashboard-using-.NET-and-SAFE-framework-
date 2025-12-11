module DataAccess

open System
open System.Collections.Concurrent
open System.Globalization
open FSharp.Data
open FSharp.Data.JsonExtensions
open Shared

// ======================= Helpers communs =======================

let private estoniaTimeZone =
    TimeZoneInfo.FindSystemTimeZoneById("Europe/Tallinn")

let private fromUnixToEstonia (timestamp: int64) : DateTime =
    DateTimeOffset.FromUnixTimeSeconds(timestamp).UtcDateTime
    |> fun utc -> TimeZoneInfo.ConvertTimeFromUtc(utc, estoniaTimeZone)

let private formatIsoAndDate (dt: DateTime) =
    dt.ToString("O"), dt.ToString("yyyy-MM-dd")

// ======================= Energy =======================

[<AutoOpen>]
module Energy =

    [<Literal>]
    let SampleCurrent =
        """{"success":true,"data":[{"timestamp":1764940500,"price":154.8600}]}"""

    [<Literal>]
    let SampleRange =
        """{
            "success": true,
            "data": {
                "ee": [
                    { "timestamp": 1764940500, "price": 154.86 }
                ],
                "fi": [],
                "lv": [],
                "lt": []
            }
        }"""

    [<Literal>]
    let SampleSystemLatest =
        """{"success":true,"data":[{"timestamp":1764956700,"production":534.7300,"consumption":1112.3300,"losses":null,"frequency":49.9900,"system_balance":-577.6000,"ac_balance":412.6800,"production_renewable":44.6800,"solar_energy_production":null}]}"""

    type EleringCurrentPrice = JsonProvider<SampleCurrent>
    type EleringPriceRange   = JsonProvider<SampleRange>
    type EleringSystemLatest = JsonProvider<SampleSystemLatest>

    // ---- Caches Energy ----

    // Prix courant : 5 minutes
    let private currentCacheTtl = TimeSpan.FromMinutes 5.
    let mutable private currentCache : (DateTime * EnergyPricePoint) option = None

    // Plages de prix : 30 minutes
    let private rangeCacheTtl = TimeSpan.FromMinutes 30.
    let private rangeCache =
        ConcurrentDictionary<string, DateTime * EnergyPricePoint array>()

    // System latest : 15 secondes
    let private systemLatestTtl = TimeSpan.FromSeconds 15.
    let mutable private systemLatestCache : (DateTime * SystemStatusPoint) option = None

    /// Prix courant avec cache
    let getCurrentEnergyPrice () = async {
        let now = DateTime.UtcNow

        match currentCache with
        | Some (ts, value) when now - ts < currentCacheTtl ->
            // Cache encore frais
            return value

        | _ ->
            try
                let! resp =
                    "https://dashboard.elering.ee/api/nps/price/EE/current"
                    |> EleringCurrentPrice.AsyncLoad

                let point = resp.Data |> Seq.head
                let estonianTime = fromUnixToEstonia point.Timestamp
                let timeIso, displayDate = formatIsoAndDate estonianTime

                let result : EnergyPricePoint =
                    { Time           = timeIso
                      DisplayDate    = displayDate
                      PriceEurPerMWh = float point.Price
                      Area           = "EE" }

                currentCache <- Some (now, result)
                return result

            with ex ->
                printfn "Failed to fetch energy price data: %O" ex

                // Si on a déjà une valeur en cache, on la réutilise
                match currentCache with
                | Some (_, value) -> return value
                | None ->
                    let now = DateTime.UtcNow
                    let timeIso, displayDate = formatIsoAndDate now
                    return
                        { Time           = timeIso
                          DisplayDate    = displayDate
                          PriceEurPerMWh = 0.
                          Area           = "EE" }
    }

    /// Série d’énergie : cache par (startIso,endIso)
    let getEnergyPriceRange (startIso: string) (endIso: string) = async {
        let now = DateTime.UtcNow
        let key = $"{startIso}|{endIso}"

        match rangeCache.TryGetValue key with
        | true, (ts, value) when now - ts < rangeCacheTtl ->
            // Cache encore valide
            return value

        | _ ->
            try
                let startEnc = Uri.EscapeDataString(startIso)
                let endEnc   = Uri.EscapeDataString(endIso)

                let url =
                    sprintf "https://dashboard.elering.ee/api/nps/price?start=%s&end=%s&fields=ee"
                        startEnc endEnc

                let! resp = url |> EleringPriceRange.AsyncLoad

                let points : EnergyPricePoint array =
                    resp.Data.Ee
                    |> Array.map (fun point ->
                        let estonianTime = fromUnixToEstonia point.Timestamp
                        let timeIso, displayDate = formatIsoAndDate estonianTime

                        { Time           = timeIso
                          DisplayDate    = displayDate
                          PriceEurPerMWh = float point.Price
                          Area           = "EE" })

                rangeCache.[key] <- (now, points)
                return points

            with ex ->
                printfn "Failed to fetch energy price range data: %O" ex
                // Fallback sur cache éventuel
                match rangeCache.TryGetValue key with
                | true, (_, value) -> return value
                | _ -> return [||]
    }

    let private jsonNumberToFloatOpt (doc: FSharp.Data.Runtime.BaseTypes.IJsonDocument) =
        match doc.JsonValue with
        | JsonValue.Null   -> None
        | JsonValue.Number n -> Some (float n)
        | _ -> None

    let getSystemLatest () = async {

        let mapPoint (p: EleringSystemLatest.Datum) : SystemStatusPoint =
            let estonianTime = fromUnixToEstonia p.Timestamp
            let timeIso, _ = formatIsoAndDate estonianTime

            let lossesOpt = jsonNumberToFloatOpt p.Losses
            let solarOpt  = jsonNumberToFloatOpt p.SolarEnergyProduction

            { Time                   = timeIso
              Production             = float p.Production
              Consumption            = float p.Consumption
              Losses                 = lossesOpt
              Frequency              = Some (float p.Frequency)
              SystemBalance          = Some (float p.SystemBalance)
              AcBalance              = Some (float p.AcBalance)
              ProductionRenewable    = Some (float p.ProductionRenewable)
              SolarEnergyProduction  = solarOpt }

        let now = DateTime.UtcNow

        match systemLatestCache with
        | Some (ts, value) when now - ts < systemLatestTtl ->
            return value

        | _ ->
            try
                let! resp =
                    "https://dashboard.elering.ee/api/system/latest"
                    |> EleringSystemLatest.AsyncLoad

                let point  = resp.Data |> Seq.head
                let mapped = mapPoint point
                systemLatestCache <- Some (now, mapped)
                return mapped

            with ex ->
                printfn "Failed to fetch system latest data: %O" ex
                match systemLatestCache with
                | Some (_, value) -> return value
                | None ->
                    let parsed = EleringSystemLatest.Parse SampleSystemLatest
                    let point  = parsed.Data |> Seq.head
                    let mapped = mapPoint point
                    systemLatestCache <- Some (now, mapped)
                    return mapped
    }

// ======================= Weather =======================

[<AutoOpen>]
module Weather =

    // SAMPLE important :
    // - ta1ha est une STRING avec virgule
    // - les autres champs montrent la structure réelle de l'API
    [<Literal>]
    let SampleObservationHotIndex = """
    {
    "entries": {
        "entry": [
        {
            "Jaam": "Tallinn-Harku",
            "LaiusSekund": "53.24",
            "rh1ha": "56.0",
            "LaiusMinut": "23",
            "shape": "POINT(24.602891666624284 59.398122222355134)",
            "LaiusKraad": "59",
            "PikkusMinut": "36",
            "ws1ha": "3,6",
            "ta1ha": "6,9",
            "kuumaindeks": "2,2",
            "ID": "49",
            "ta1hx": "7,4",
            "PikkusKraad": "24",
            "PikkusSekund": "10.41"
        },
        {
            "Jaam": "Tallinn-Harku",
            "ID": "49"
        }
        ]
    }
    }
    """

    // IMPORTANT : pas de Culture, et InferTypesFromValues = false
    // => Ta1ha : string option
    type ObservationHotIndex =
        JsonProvider<SampleObservationHotIndex, InferTypesFromValues = false>

    let private tallinnHistoryStationName = "Tallinn-Harku"

    // Cache météo historique : par (startIso,endIso), TTL 6h
    let private weatherCacheTtl = TimeSpan.FromHours 6.
    let private weatherCache =
        ConcurrentDictionary<string, DateTime * WeatherForecastPoint array>()

    let private tryParseFloatWithComma (s: string) : float option =
        let s = s.Trim()
        if String.IsNullOrWhiteSpace s then None
        else
            let normalized = s.Replace(",", ".")
            match Double.TryParse(
                      normalized,
                      NumberStyles.Float,
                      CultureInfo.InvariantCulture) with
            | true, v -> Some v
            | _       -> None

    let private mapObservationToPoint
        (date: DateTime)
        (hour: int)
        (e: ObservationHotIndex.Entry)
        : WeatherForecastPoint =

        let dt =
            DateTime(
                date.Year, date.Month, date.Day,
                hour, 0, 0,
                DateTimeKind.Utc
            )

        let iso, _ = formatIsoAndDate dt
        let display = iso.Substring(0, 10)

        let tempOpt : float option =
            e.Ta1ha |> Option.bind tryParseFloatWithComma

        { Time        = iso
          DisplayDate = display
          Temperature = tempOpt }

    let getWeatherHistoryTallinn (startIso: string) (endIso: string) = async {

        let now = DateTime.UtcNow
        let key = $"{startIso}|{endIso}"

        match weatherCache.TryGetValue key with
        | true, (ts, value) when now - ts < weatherCacheTtl ->
            return value

        | _ ->
            let startDate =
                DateTime.Parse(startIso, null, DateTimeStyles.RoundtripKind).Date

            let endDate =
                DateTime.Parse(endIso, null, DateTimeStyles.RoundtripKind).Date

            // range de dates [startDate .. endDate]
            let rec loop (d: DateTime) acc =
                if d > endDate then List.rev acc
                else loop (d.AddDays(1.0)) (d :: acc)

            let days = loop startDate []

            // 1 seul point par jour : par ex. 12h
            let requests =
                [ for d in days do
                    let hour = 12
                    yield d, hour ]

            try
                let! results =
                    requests
                    |> List.map (fun (d, hour) -> async {
                        let dateStr = d.ToString("yyyy-MM-dd")
                        let hourStr = hour.ToString("00")

                        let url =
                            sprintf
                                "https://publicapi.envir.ee/v1/temperature/observationHotIndex?date=%s&hour=%s"
                                dateStr hourStr

                        try
                            let! jsonStr =
                                Http.AsyncRequestString(
                                    url,
                                    httpMethod = "GET",
                                    headers = [ "accept", "application/json" ]
                                )

                            let resp = ObservationHotIndex.Parse jsonStr

                            let maybeTallinn =
                                resp.Entries.Entry
                                |> Array.tryFind (fun e -> e.Jaam = tallinnHistoryStationName)

                            match maybeTallinn with
                            | Some entry ->
                                let point = mapObservationToPoint d hour entry
                                match point.Temperature with
                                | Some _ -> return Some point
                                | None   -> return None
                            | None ->
                                return None

                        with ex ->
                            printfn "Weather history API error (%s %s): %s" dateStr hourStr ex.Message
                            return None
                    })
                    |> Async.Parallel

                let points =
                    results
                    |> Array.choose id
                    |> Array.sortBy (fun p -> p.Time)

                weatherCache.[key] <- (now, points)
                return points

            with ex ->
                printfn "Weather history API error (range %s - %s): %O" startIso endIso ex
                match weatherCache.TryGetValue key with
                | true, (_, value) -> return value
                | _ -> return [||]
    }
