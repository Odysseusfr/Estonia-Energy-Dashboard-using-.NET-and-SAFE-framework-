module DataAccess

open System
open FSharp.Data
open Shared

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

    type EleringCurrentPrice = JsonProvider<SampleCurrent>
    type EleringPriceRange  = JsonProvider<SampleRange>

    /// Prix courant
    let getCurrentEnergyPrice () = async {
        try
            let! resp =
                "https://dashboard.elering.ee/api/nps/price/EE/current"
                |> EleringCurrentPrice.AsyncLoad

            let point = resp.Data |> Seq.head

            let utc =
                DateTimeOffset.FromUnixTimeSeconds(point.Timestamp)
                    .UtcDateTime

            let tz = TimeZoneInfo.FindSystemTimeZoneById("Europe/Tallinn")
            let estonianTime = TimeZoneInfo.ConvertTimeFromUtc(utc, tz)

            let timeIso      = estonianTime.ToString("O")
            let displayDate  = estonianTime.ToString("yyyy-MM-dd")

            let result : EnergyPricePoint =
                { Time           = timeIso
                  DisplayDate    = displayDate
                  PriceEurPerMWh = float point.Price
                  Area           = "EE" }

            return result

        with ex ->
            printfn "Failed to fetch energy price data: %O" ex

            let now = DateTime.UtcNow
            let timeIso     = now.ToString("O")
            let displayDate = now.ToString("yyyy-MM-dd")

            return
                { Time           = timeIso
                  DisplayDate    = displayDate
                  PriceEurPerMWh = 0.
                  Area           = "EE" }

    }

    let getEnergyPriceRange (startIso: string) (endIso: string) = async {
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
                    let utc =
                        DateTimeOffset.FromUnixTimeSeconds(point.Timestamp)
                            .UtcDateTime
                    let tz = TimeZoneInfo.FindSystemTimeZoneById("Europe/Tallinn")
                    let estonianTime = TimeZoneInfo.ConvertTimeFromUtc(utc, tz)

                    let timeIso     = estonianTime.ToString("O")
                    let displayDate = estonianTime.ToString("yyyy-MM-dd")

                    { Time           = timeIso
                      DisplayDate    = displayDate
                      PriceEurPerMWh = float point.Price
                      Area           = "EE" })

            return points

        with ex ->
            printfn "Failed to fetch energy price range data: %O" ex
            return [||]
    }

    [<Literal>]
    let SampleSystemLatest =
        """{"success":true,"data":[{"timestamp":1764956700,"production":534.7300,"consumption":1112.3300,"losses":null,"frequency":49.9900,"system_balance":-577.6000,"ac_balance":412.6800,"production_renewable":44.6800,"solar_energy_production":null}]}"""

    type EleringSystemLatest = JsonProvider<SampleSystemLatest>

    let getSystemLatest () = async {

        let mapPoint (p: EleringSystemLatest.Datum) : SystemStatusPoint =
            let utc =
                DateTimeOffset.FromUnixTimeSeconds(p.Timestamp)
                    .UtcDateTime
            let tz = TimeZoneInfo.FindSystemTimeZoneById("Europe/Tallinn")
            let estonianTime = TimeZoneInfo.ConvertTimeFromUtc(utc, tz)
            let timeIso = estonianTime.ToString("O")

            let jsonNumberToFloatOpt (doc: FSharp.Data.Runtime.BaseTypes.IJsonDocument) =
                match doc.JsonValue with
                | JsonValue.Null -> None
                | JsonValue.Number n -> Some (float n)
                | _ -> None

            let lossesOpt = jsonNumberToFloatOpt p.Losses
            let solarOpt  = jsonNumberToFloatOpt p.SolarEnergyProduction

            { Time = timeIso
              Production = float p.Production
              Consumption = float p.Consumption
              Losses = lossesOpt
              Frequency = Some (float p.Frequency)
              SystemBalance = Some (float p.SystemBalance)
              AcBalance = Some (float p.AcBalance)
              ProductionRenewable = Some (float p.ProductionRenewable)
              SolarEnergyProduction = solarOpt }

        try
            let! resp =
                "https://dashboard.elering.ee/api/system/latest"
                |> EleringSystemLatest.AsyncLoad

            let point = resp.Data |> Seq.head
            return mapPoint point

        with ex ->
            printfn "Failed to fetch system latest data: %O" ex
            let parsed = EleringSystemLatest.Parse SampleSystemLatest
            let point = parsed.Data |> Seq.head
            return mapPoint point
    }


// ======================= Weather =======================

[<AutoOpen>]
module Weather =

    open FSharp.Data

    [<Literal>]
    let SampleMobileForecast = """
{
  "entries": {
    "entry": [
      {
        "LaiusMinut":"58",
        "Time":"2025-12-06T18:00:00.000+02:00",
        "paring":"999",
        "wl1ha":null,
        "tuulekylm":"0,8",
        "rhins":"95",
        "kuumaindeks":"-0,0",
        "ID":"54",
        "nahtusEng":"light rain",
        "tains_aeg":"2025-12-06T16:00:14.000+02:00",
        "Jaam":"Kuusiku",
        "LaiusSekund":"23.43",
        "wl1ha_bk77":null,
        "uv1ma":null,
        "ws1hx":"6.8",
        "pr1hs":"0,6",
        "LaiusKraad":"58",
        "wd10ma":"156.000",
        "nahtusRus":"\u0441\u043b\u0430\u0431\u044b\u0439 \u0434\u043e\u0436\u0434\u044c",
        "county_ehak":"71",
        "PikkusMinut":"44",
        "wt1ha":null,
        "ametliknimi":"Kuusiku MJ",
        "tains":"3.9",
        "nahtusEst":"n\u00f5rk vihm",
        "ws10ma":"3.7",
        "ws10ma_aeg":"2025-12-06T16:00:14.000+02:00",
        "PikkusKraad":"24",
        "vis1ma":"20000",
        "qffins":"1017,0",
        "PikkusSekund":"2.2",
        "pr1hs_aeg":"2025-12-06T16:00:14.000+02:00",
        "sunrise":"2025-12-06T07:00:52Z",
        "sunset":"2025-12-06T13:23:32Z",
        "sunrise_eet":"2025-12-06T09:00:52.000+02:00",
        "sunset_eet":"2025-12-06T15:23:32.000+02:00",
        "location": {
          "long_address":"Harju maakond, Tallinn, P\u00f5hja-Tallinna linnaosa",
          "county":"Harju maakond",
          "county_ehak":"37"
        }
      }
    ]
  }
}
"""

    type MobileForecast = JsonProvider<SampleMobileForecast>

    let mapEntryToPoint (e: MobileForecast.Entry) : WeatherForecastPoint =
        let iso      = e.Time.ToString("O")
        let display  = iso.Substring(0, 10)

        { Time        = iso
          DisplayDate = display
          Temperature = Some (float e.Tains) }

    let getWeatherForecastTallinn () = async {
        let url =
            "https://ilmmicroservice.envir.ee/api/forecasts/mobileLocationForecast?latitude=59.442321&longitude=24.721255&stationId=54"

        let mapRoot (root: MobileForecast.Root) : WeatherForecastPoint array =
            root.Entries.Entry
            |> Array.map mapEntryToPoint

        try
            let! jsonStr =
                Http.AsyncRequestString(
                    url,
                    httpMethod = "GET",
                    headers = [ "accept", "application/json" ]
                )

            let resp = MobileForecast.Parse jsonStr
            return mapRoot resp

        with ex ->
            printfn "Weather API error (mobileLocationForecast): %s" ex.Message

            let resp = MobileForecast.Parse SampleMobileForecast
            return mapRoot resp
    }
