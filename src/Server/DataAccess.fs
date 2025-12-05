module DataAccess

open System
open FSharp.Data
open Shared

[<AutoOpen>]
module Energy =
    open System
    open FSharp.Data
    open Shared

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

            let time =
                let utc =
                    DateTimeOffset.FromUnixTimeSeconds(point.Timestamp)
                        .UtcDateTime
                let tz = TimeZoneInfo.FindSystemTimeZoneById("Europe/Tallinn")
                let estonianTime = TimeZoneInfo.ConvertTimeFromUtc(utc, tz)
                estonianTime.ToString("O")

            let result : EnergyPricePoint = {
                Time = time
                PriceEurPerMWh = float point.Price
                Area = "EE"
            }

            return result
        with ex ->
            printfn "Failed to fetch energy price data: %O" ex
            return {
                Time = DateTime.UtcNow.ToString("O")
                PriceEurPerMWh = 0.
                Area = "EE"
            }
    }

    let getEnergyPriceRange (startIso: string) (endIso: string) = async {
        try
            let startEnc = Uri.EscapeDataString(startIso)
            let endEnc   = Uri.EscapeDataString(endIso)

            let url =
                sprintf "https://dashboard.elering.ee/api/nps/price?start=%s&end=%s&fields=ee"
                    startEnc endEnc

            let! resp = url |> EleringPriceRange.AsyncLoad

            let points =
                resp.Data.Ee
                |> Array.map (fun point ->
                    let time =
                        let utc =
                            DateTimeOffset.FromUnixTimeSeconds(point.Timestamp)
                                .UtcDateTime
                        let tz = TimeZoneInfo.FindSystemTimeZoneById("Europe/Tallinn")
                        let estonianTime = TimeZoneInfo.ConvertTimeFromUtc(utc, tz)
                        estonianTime.ToString("O")

                    {
                        Time = time
                        PriceEurPerMWh = float point.Price
                        Area = "EE"
                    })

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
            let time =
                let utc =
                    DateTimeOffset.FromUnixTimeSeconds(p.Timestamp)
                        .UtcDateTime
                let tz = TimeZoneInfo.FindSystemTimeZoneById("Europe/Tallinn")
                let estonianTime = TimeZoneInfo.ConvertTimeFromUtc(utc, tz)
                estonianTime.ToString("O")

            let jsonNumberToFloatOpt (doc: FSharp.Data.Runtime.BaseTypes.IJsonDocument) =
                match doc.JsonValue with
                | JsonValue.Null -> None
                | JsonValue.Number n -> Some (float n)
                | _ -> None

            let lossesOpt = jsonNumberToFloatOpt p.Losses
            let solarOpt  = jsonNumberToFloatOpt p.SolarEnergyProduction

            {
                Time = time
                Production = float p.Production
                Consumption = float p.Consumption

                Losses = lossesOpt
                Frequency = Some (float p.Frequency)
                SystemBalance = Some (float p.SystemBalance)
                AcBalance = Some (float p.AcBalance)
                ProductionRenewable = Some (float p.ProductionRenewable)
                SolarEnergyProduction = solarOpt
            }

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