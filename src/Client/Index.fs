module Index

open Elmish
open Feliz
open Feliz.Bulma
open Feliz.Recharts
open Fable.Remoting.Client
open Shared
open System

// ----------------- State -----------------

type ServerState =
    | Idle
    | Loading
    | ServerError of string

type Model = {
    ServerState: ServerState
    CurrentPrice: EnergyPricePoint option
    PriceStartDate: string
    PriceEndDate: string
    PriceSeries: EnergyPricePoint array option
    Error: string option
    SystemStatus: SystemStatusPoint option
    WeatherHistory: WeatherForecastPoint array option
    CorrelatedSeries: CorrelatedPoint array option
}

type Msg =
    | LoadCurrentPrice
    | GotCurrentPrice of EnergyPricePoint
    | PriceStartChanged of string
    | PriceEndChanged of string
    | LoadPriceRange
    | GotPriceRange of EnergyPricePoint array
    | LoadSystemStatus
    | GotSystemStatus of SystemStatusPoint
    | LoadWeatherHistory
    | GotWeatherHistory of WeatherForecastPoint array
    | ErrorMsg of string

let today = System.DateTime.Today
let oneYearAgo = today.AddYears(-1)
let defaultStart = oneYearAgo.AddDays(1.0).ToString("yyyy-MM-dd")
let defaultEnd   = today.ToString("yyyy-MM-dd")

let dojoApi =
    Remoting.createApi ()
    |> Remoting.withRouteBuilder Route.builder
    |> Remoting.buildProxy<IDojoApi>

let init () =
    let model = {
        ServerState      = Idle
        CurrentPrice     = None
        PriceStartDate   = defaultStart
        PriceEndDate     = defaultEnd
        PriceSeries      = None
        Error            = None
        SystemStatus     = None
        WeatherHistory   = None
        CorrelatedSeries = None
    }
    model,
    Cmd.batch [
        Cmd.ofMsg LoadCurrentPrice
        Cmd.ofMsg LoadSystemStatus
    ]

// ----------------- Helpers -----------------

let toIsoStartEnd (startDateStr: string) (endDateStr: string) =
    let parseDate (s: string) =
        let d = System.DateTime.Parse(s).Date
        System.DateTime.SpecifyKind(d, System.DateTimeKind.Utc)

    let startDateUtc = parseDate startDateStr
    let endDateUtc   = parseDate endDateStr

    let startDay = startDateUtc.ToString("yyyy-MM-dd")
    let endDay   = endDateUtc.ToString("yyyy-MM-dd")

    let startIso = sprintf "%sT00:00:00Z" startDay
    let endIso   = sprintf "%sT23:59:59Z" endDay

    startIso, endIso

let loadCurrentPrice () = async {
    let! p = dojoApi.GetEnergy ()
    return p
}

let loadPriceRange (startDateStr: string, endDateStr: string) = async {
    let startIso, endIso = toIsoStartEnd startDateStr endDateStr
    let! series = dojoApi.GetEnergyRange startIso endIso
    return series
}

let loadSystemStatus () = async {
    let! s = dojoApi.GetSystemLatest ()
    return s
}

let loadWeatherHistory (startDateStr: string, endDateStr: string) = async {
    let startIso, endIso = toIsoStartEnd startDateStr endDateStr
    let! hist = dojoApi.GetTallinnWeatherHistory startIso endIso
    return hist
}

let private hourKey (iso: string) =
    if String.IsNullOrEmpty iso then iso
    elif iso.Length >= 13 then iso.Substring(0, 13)
    else iso

let private buildCorrelatedSeries
    (prices: EnergyPricePoint array)
    (weather: WeatherForecastPoint array) : CorrelatedPoint array =

    let priceMap =
        prices
        |> Array.map (fun p ->
            let k = hourKey p.Time
            k, p.PriceEurPerMWh)
        |> dict

    let tempMap =
        weather
        |> Array.map (fun w ->
            let k = hourKey w.Time
            k, w.Temperature)
        |> dict

    let allKeys =
        Seq.append (priceMap.Keys :> _ seq) (tempMap.Keys :> _ seq)
        |> Seq.distinct
        |> Seq.sort
        |> Seq.toArray

    let mutable lastTemp : float option = None

    allKeys
    |> Array.map (fun k ->
        let priceOpt =
            if priceMap.ContainsKey k then Some priceMap.[k] else None

        let tempOpt =
            if tempMap.ContainsKey k then
                let t = tempMap.[k]
                lastTemp <- t
                t
            else
                lastTemp

        {
            Time        = k
            DisplayDate = k.Substring(0, 10)
            Price       = priceOpt
            Temperature = tempOpt
        })

let private recomputeCorrelation (model: Model) : CorrelatedPoint array option =
    match model.PriceSeries, model.WeatherHistory with
    | Some prices, Some weather when prices.Length > 0 && weather.Length > 0 ->
        let filterByRange (series: 'a array) (getTime: 'a -> string) =
            let startDate, endDate =
                let s = DateTime.Parse(model.PriceStartDate).Date
                let e = DateTime.Parse(model.PriceEndDate).Date.AddDays(1.0).AddSeconds(-1.0)
                s, e
            series
            |> Array.filter (fun p ->
                match DateTime.TryParse(getTime p) with
                | true, dt -> dt >= startDate && dt <= endDate
                | _ -> false)

        let pricesFiltered  = filterByRange prices  (fun p -> p.Time)
        let weatherFiltered = filterByRange weather (fun w -> w.Time)

        if pricesFiltered.Length > 0 && weatherFiltered.Length > 0 then
            buildCorrelatedSeries pricesFiltered weatherFiltered |> Some
        else
            None
    | _ -> None

// ----------------- Update -----------------

let update msg model =
    match msg with
    | LoadCurrentPrice ->
        { model with ServerState = Loading; Error = None },
        Cmd.OfAsync.either
            loadCurrentPrice
            ()
            GotCurrentPrice
            (fun ex -> ErrorMsg ex.Message)

    | GotCurrentPrice price ->
        { model with
            CurrentPrice = Some price
            ServerState = Idle
            Error = None },
        Cmd.none

    | PriceStartChanged s ->
        { model with PriceStartDate = s }, Cmd.none

    | PriceEndChanged s ->
        { model with PriceEndDate = s }, Cmd.none

    | LoadPriceRange ->
        let startDate = DateTime.Parse(model.PriceStartDate).Date
        let endDate   = DateTime.Parse(model.PriceEndDate).Date

        let span = endDate - startDate

        if span.TotalDays > 365.0 then
            { model with
                ServerState = ServerError "Maximum period is 1 year."
                Error = Some "Maximum period is 1 year. Please choose a shorter date range." },
            Cmd.none
        else
            { model with ServerState = Loading; Error = None },
            Cmd.batch [
                Cmd.OfAsync.either
                    loadPriceRange
                    (model.PriceStartDate, model.PriceEndDate)
                    GotPriceRange
                    (fun ex -> ErrorMsg ex.Message)

                Cmd.OfAsync.either
                    loadWeatherHistory
                    (model.PriceStartDate, model.PriceEndDate)
                    GotWeatherHistory
                    (fun ex -> ErrorMsg ex.Message)
            ]

    | GotPriceRange series ->
        if isNull (box series) || series.Length = 0 then
            { model with
                PriceSeries = None
                ServerState = Idle
                Error = Some "No data available for this date range." },
            Cmd.none
        else
            let newModel =
                { model with
                    PriceSeries = Some series
                    ServerState = Idle
                    Error = None }
            let correlated = recomputeCorrelation newModel
            { newModel with CorrelatedSeries = correlated }, Cmd.none

    | LoadSystemStatus ->
        { model with ServerState = Loading; Error = None },
        Cmd.OfAsync.either
            loadSystemStatus
            ()
            GotSystemStatus
            (fun ex -> ErrorMsg ex.Message)

    | GotSystemStatus status ->
        { model with
            SystemStatus = Some status
            ServerState = Idle },
        Cmd.none

    | LoadWeatherHistory ->
        { model with ServerState = Loading; Error = None },
        Cmd.OfAsync.either
            loadWeatherHistory
            (model.PriceStartDate, model.PriceEndDate)
            GotWeatherHistory
            (fun ex -> ErrorMsg ex.Message)

    | GotWeatherHistory history ->
        let newModel =
            { model with
                WeatherHistory = Some history
                ServerState = Idle
                Error = None }
        let correlated = recomputeCorrelation newModel
        { newModel with CorrelatedSeries = correlated }, Cmd.none

    | ErrorMsg msg ->
        { model with
            ServerState = ServerError msg
            Error = Some msg },
        Cmd.none

// ----------------- View parts -----------------

[<AutoOpen>]
module ViewParts =

    type CorrChartPoint =
        { Time        : string
          DisplayDate : string
          Price       : float option
          Temperature : float option }

    let widget (title: string) (content: ReactElement list) =
        Bulma.box [
            prop.style [
                style.backgroundColor "#0b1120"
                style.borderRadius 14
                style.boxShadow(0, 18, 40, "rgba(15,23,42,0.45)")
                style.border(1, borderStyle.solid, "#1f2937")
                style.padding 20
            ]
            prop.children [
                // header coloré
                Html.div [
                    prop.style [
                        style.display.flex
                        style.justifyContent.spaceBetween
                        style.alignItems.center
                        style.marginBottom 12
                    ]
                    prop.children [
                        Bulma.subtitle [
                            color.hasTextWhite
                            prop.style [
                                style.fontSize (length.em 1.2)
                                style.marginBottom 0
                            ]
                            prop.text title
                        ]
                    ]
                ]
                Html.hr [
                    prop.style [
                        style.borderTop(1, borderStyle.solid, "#1f2937")
                        style.marginBottom 14
                        style.marginTop 4
                    ]
                ]
                Html.div [
                    prop.children content
                ]
            ]
        ]

    // --- KPI cards ---

    let private kpiTile (title:string) (value:string) (unitText:string) (bg:string) =
        Bulma.box [
            prop.style [
                style.backgroundImage "linear-gradient(135deg, rgba(15,118,110,0.9), rgba(37,99,235,0.9))"
                style.backgroundColor bg
                style.color "#e5e7eb"
                style.borderRadius 14
                style.boxShadow(0, 10, 22, "rgba(15,23,42,0.45)")
                // ↓ moins de padding et moins de hauteur
                style.padding 12
                style.height (length.px 105)
                style.border(1, borderStyle.solid, "rgba(148,163,184,0.35)")
            ]
            prop.children [
                Html.p [
                    prop.style [
                        style.fontSize (length.em 0.8)
                        style.opacity 0.9
                        style.marginBottom 2
                        style.letterSpacing (length.em 0.06)
                        style.textTransform.uppercase
                    ]
                    prop.text title
                ]
                Html.p [
                    prop.style [
                        style.fontSize (length.em 1.6)
                        style.fontWeight.bold
                        style.marginBottom 2
                    ]
                    prop.text (if String.IsNullOrWhiteSpace value then "-" else value)
                ]
                if String.IsNullOrWhiteSpace unitText then
                    Html.none
                else
                    Html.p [
                        prop.style [
                            style.fontSize (length.em 0.75)
                            style.opacity 0.85
                        ]
                        prop.text unitText
                    ]
            ]
        ]

    let overviewTiles (model: Model) =
        let priceValue, priceUnit =
            match model.CurrentPrice with
            | Some p -> sprintf "%.1f" p.PriceEurPerMWh, "€/MWh (current)"
            | None   -> "-", "€/MWh (current)"

        let prodValue =
            match model.SystemStatus with
            | Some s -> sprintf "%.0f" s.Production
            | None   -> "-"

        let consValue =
            match model.SystemStatus with
            | Some s -> sprintf "%.0f" s.Consumption
            | None   -> "-"

        let freqValue =
            match model.SystemStatus |> Option.bind (fun s -> s.Frequency) with
            | Some f -> sprintf "%.2f" f
            | None   -> "-"

        Bulma.columns [
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "Electricity price" priceValue priceUnit "#6366f1"
                ]
            ]
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "Production" prodValue "MW (Estonia)" "#22c55e"
                ]
            ]
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "Consumption" consValue "MW (Estonia)" "#f97316"
                ]
            ]
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "Grid frequency" freqValue "Hz" "#ec4899"
                ]
            ]
        ]

    let overviewTempTile (model: Model) =
        let statusOpt = model.SystemStatus

        let acValue, acUnit =
            match statusOpt |> Option.bind (fun s -> s.AcBalance) with
            | Some v -> sprintf "%.1f" v, "MW AC balance"
            | None   -> "-", "MW AC balance"

        let renewableValue, renewableUnit =
            match statusOpt |> Option.bind (fun s -> s.ProductionRenewable) with
            | Some v -> sprintf "%.1f" v, "MW renewable"
            | None   -> "-", "MW renewable"

        let solarValue, solarUnit =
            match statusOpt |> Option.bind (fun s -> s.SolarEnergyProduction) with
            | Some v -> sprintf "%.1f" v, "MW solar"
            | None   -> "-", "MW solar"

        let tempValue, tempUnit =
            match model.WeatherHistory with
            | Some series when series.Length > 0 ->
                let last =
                    series
                    |> Array.sortBy (fun p -> p.Time)
                    |> Array.last
                match last.Temperature with
                | Some t -> sprintf "%.1f" t, "°C (historical last)"
                | None   -> "-", "°C (historical last)"
            | _ -> "-", "°C (historical last)"

        Bulma.columns [
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "AC balance" acValue acUnit "#0ea5e9"
                ]
            ]
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "Renewable production" renewableValue renewableUnit "#22c55e"
                ]
            ]
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "Solar production" solarValue solarUnit "#facc15"
                ]
            ]
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "Tallinn temperature" tempValue tempUnit "#f97316"
                ]
            ]
        ]

    let energyWidget (energy: EnergyPricePoint) =
        let cellStyle =
            prop.style [
                style.backgroundColor "#020617"
                style.color "#e5e7eb"
            ]

        widget "Current electricity price (Estonia)" [
            Bulma.table [
                table.isFullWidth
                prop.style [
                    style.backgroundColor "#020617"
                    style.color "#e5e7eb"
                    style.borderRadius 8
                ]
                prop.children [
                    Html.tbody [

                        Html.tr [
                            Html.th [
                                cellStyle
                                prop.text "Area"
                            ]
                            Html.td [
                                cellStyle
                                prop.text energy.Area
                            ]
                        ]

                        Html.tr [
                            Html.th [
                                cellStyle
                                prop.text "Time"
                            ]
                            Html.td [
                                cellStyle
                                prop.text (energy.Time.ToString())
                            ]
                        ]

                        Html.tr [
                            Html.th [
                                cellStyle
                                prop.text "Price"
                            ]
                            Html.td [
                                cellStyle
                                prop.text (sprintf "%.2f €/MWh" energy.PriceEurPerMWh)
                            ]
                        ]
                    ]
                ]
            ]
        ]


    // --- Graphs ---

        // --- Graphs ---

    let energyHistoryWidget (series: EnergyPricePoint array) =
        let filtered =
            series
            |> Array.sortBy (fun p -> p.Time)

        widget "Evolution of prices over time" [
            Recharts.responsiveContainer [
                // ↓ avant 320
                responsiveContainer.height 240
                responsiveContainer.chart (
                    Recharts.lineChart [
                        lineChart.data filtered
                        // ↓ marges un peu réduites
                        lineChart.margin (10, 10, 5, 0)
                        lineChart.children [
                            Recharts.cartesianGrid [
                                cartesianGrid.stroke "#1f2937"
                                cartesianGrid.strokeDasharray (3, 3)
                            ]

                            Recharts.xAxis [
                                xAxis.dataKey (fun (p: EnergyPricePoint) -> p.DisplayDate)
                            ]

                            Recharts.yAxis [
                                yAxis.dataKey (fun (p: EnergyPricePoint) -> p.PriceEurPerMWh)
                            ]

                            Recharts.tooltip []

                            Recharts.line [
                                line.monotone
                                line.isAnimationActive false
                                line.dot false
                                line.strokeWidth 2
                                line.stroke "#6366f1"
                                line.dataKey (fun (p: EnergyPricePoint) -> p.PriceEurPerMWh)
                            ]
                        ]
                    ]
                )
            ]
        ]

    let temperatureHistoryWidget (series: WeatherForecastPoint array) =
        let filtered =
            series
            |> Array.sortBy (fun p -> p.Time)

        widget "Temperature in Tallinn over time" [
            Recharts.responsiveContainer [
                // ↓ avant 320
                responsiveContainer.height 240
                responsiveContainer.chart (
                    Recharts.lineChart [
                        lineChart.data filtered
                        lineChart.margin (10, 10, 5, 0)
                        lineChart.children [
                            Recharts.cartesianGrid [
                                cartesianGrid.stroke "#1f2937"
                                cartesianGrid.strokeDasharray (3, 3)
                            ]

                            Recharts.xAxis [
                                xAxis.dataKey (fun (p: WeatherForecastPoint) -> p.DisplayDate)
                            ]

                            Recharts.yAxis [
                                yAxis.dataKey (fun (p: WeatherForecastPoint) ->
                                    p.Temperature |> Option.defaultValue System.Double.NaN)
                            ]

                            Recharts.tooltip []

                            Recharts.line [
                                line.monotone
                                line.isAnimationActive false
                                line.dot false
                                line.strokeWidth 2
                                line.stroke "#f97316"
                                line.dataKey (fun (p: WeatherForecastPoint) ->
                                    p.Temperature |> Option.defaultValue System.Double.NaN)
                                line.name "Temperature (°C)"
                            ]
                        ]
                    ]
                )
            ]
        ]

    let priceWeatherCorrelationWidget (series: CorrelatedPoint array) =
        let filteredRaw =
            series
            |> Array.sortBy (fun p -> p.Time)

        let chartData : CorrChartPoint array =
            filteredRaw
            |> Array.map (fun p ->
                { Time        = p.Time
                  DisplayDate = p.DisplayDate
                  Price       = p.Price
                  Temperature = p.Temperature })

        widget "Price vs temperature (Tallinn)" [
            Recharts.responsiveContainer [
                // ↓ avant 340
                responsiveContainer.height 260
                responsiveContainer.chart (
                    Recharts.lineChart [
                        lineChart.data chartData
                        lineChart.margin (10, 10, 5, 0)
                        lineChart.children [
                            Recharts.cartesianGrid [
                                cartesianGrid.stroke "#1f2937"
                                cartesianGrid.strokeDasharray (3, 3)
                            ]

                            Recharts.xAxis [
                                xAxis.dataKey (fun (p: CorrChartPoint) -> p.DisplayDate)
                            ]

                            Recharts.yAxis [
                                yAxis.yAxisId "left"
                            ]

                            Recharts.yAxis [
                                yAxis.yAxisId "right"
                                yAxis.orientation.right
                            ]

                            Recharts.tooltip []
                            Recharts.legend []

                            Recharts.line [
                                line.yAxisId "left"
                                line.monotone
                                line.isAnimationActive false
                                line.dot false
                                line.strokeWidth 2
                                line.stroke "#6366f1"
                                line.name "Price (€/MWh)"
                                line.dataKey (fun (p: CorrChartPoint) ->
                                    p.Price |> Option.defaultValue Double.NaN)
                            ]

                            Recharts.line [
                                line.yAxisId "right"
                                line.monotone
                                line.isAnimationActive false
                                line.dot false
                                line.strokeWidth 2
                                line.stroke "#f97316"
                                line.name "Temperature (°C)"
                                line.dataKey (fun (p: CorrChartPoint) ->
                                    p.Temperature |> Option.defaultValue Double.NaN)
                            ]
                        ]
                    ]
                )
            ]
        ]

// ----------------- Layout -----------------

let navbar =
    Bulma.navbar [
        color.isPrimary
        prop.style [
            style.position.sticky
            style.top 0
            style.zIndex 1000
            style.backgroundImage "linear-gradient(90deg,#0f172a,#1d4ed8)"
            style.minHeight (length.vh 8)
            style.boxShadow(0, 10, 25, "rgba(15,23,42,0.6)")
        ]
        prop.children [
            Bulma.navbarBrand.a [
                prop.children [
                    Bulma.navbarItem.div [
                        Bulma.title [
                            Html.span [
                                prop.style [
                                    style.color "#e5e7eb"
                                    style.fontWeight.bold
                                    style.fontSize (length.em 1.3)
                                    style.letterSpacing (length.em 0.06)
                                ]
                                prop.text "Estonia Energy Dashboard"
                            ]
                        ]
                    ]
                ]
            ]
        ]
    ]

let view (model: Model) dispatch =
    Html.div [
        prop.style [
            style.backgroundImage "radial-gradient(circle at top,#1d4ed8 0,#020617 55%)"
            style.backgroundColor "#020617"
            style.minHeight (length.vh 100)
            style.paddingBottom 40
        ]
        prop.children [
            navbar

            // Hero / intro
            Bulma.section [
                Bulma.box [
                    prop.style [
                        style.borderRadius 16
                        style.boxShadow(0, 18, 40, "rgba(15,23,42,0.6)")
                        style.backgroundImage "linear-gradient(135deg,#1d4ed8,#0f766e)"
                        style.border(1, borderStyle.solid, "rgba(191,219,254,0.4)")
                    ]
                    prop.children [
                        Bulma.title [
                            color.hasTextWhite
                            prop.style [
                                style.fontSize (length.em 2.0)
                            ]
                            prop.text "Real-time electricity insights for Estonia"
                        ]
                        Bulma.subtitle [
                            color.hasTextWhite
                            prop.style [
                                style.opacity 0.9
                            ]
                            prop.text "Monitor current prices, grid status, and historical trends with live Elering and weather data."
                        ]
                    ]
                ]
            ]

                        // Section 1 : overview
            Bulma.section [
                // ↓ tu peux aussi mettre 0 si tu veux encore plus compact
                prop.style [ style.marginTop 6 ]
                prop.children [
                    Bulma.box [
                        prop.style [
                            style.boxShadow(0, 12, 30, "rgba(15,23,42,0.6)")
                            style.borderRadius 14
                            style.backgroundColor "rgba(15,23,42,0.9)"
                            style.border(1, borderStyle.solid, "#1f2937")
                            // ↓ on réduit le padding interne de la box overview
                            style.paddingTop 10
                            style.paddingBottom 10
                        ]
                        prop.children [
                            Bulma.level [
                                Bulma.levelLeft [
                                    Bulma.levelItem [
                                        Bulma.title [
                                            color.hasTextWhite
                                            prop.style [ style.marginBottom 8 ]
                                            prop.text "Real-time overview"
                                        ]
                                    ]
                                ]
                                Bulma.levelRight [
                                    Bulma.levelItem [
                                        Bulma.button.a [
                                            color.hasTextWhite
                                            if model.ServerState = Loading then button.isLoading
                                            prop.style [
                                                style.fontSize (length.em 0.95)
                                                style.fontWeight.bold
                                                style.backgroundImage "linear-gradient(135deg,#6366f1,#0ea5e9)"
                                                style.borderRadius 999
                                                style.border(0, borderStyle.none, "transparent")
                                                style.paddingLeft 14
                                                style.paddingRight 14
                                                style.paddingTop 6
                                                style.paddingBottom 6
                                            ]
                                            prop.text "Refresh overview"
                                            prop.onClick (fun _ ->
                                                dispatch LoadCurrentPrice
                                                dispatch LoadSystemStatus
                                            )
                                        ]
                                    ]
                                ]
                            ]

                            // KPI prix / prod / conso / fréquence
                            overviewTiles model

                            // KPI AC / renouvelable / solaire / température
                            overviewTempTile model

                            // Widget prix courant
                            Bulma.columns [
                                Bulma.column [
                                    column.isHalf
                                    prop.children [
                                        match model.CurrentPrice with
                                        | Some p -> energyWidget p
                                        | None ->
                                            Html.p [
                                                prop.style [ style.color "#e5e7eb" ]
                                                prop.text "No price data yet."
                                            ]
                                    ]
                                ]
                            ]
                        ]
                    ]
                ]
            ]

            // Historical prices
            Bulma.section [
                prop.style [ style.marginTop 20 ]
                prop.children [
                    Bulma.box [
                        prop.style [
                            style.boxShadow(0, 16, 40, "rgba(15,23,42,0.7)")
                            style.borderRadius 16
                            style.backgroundColor "rgba(15,23,42,0.9)"
                            style.border(1, borderStyle.solid, "#1f2937")
                        ]
                        prop.children [
                            Bulma.level [
                                Bulma.levelLeft [
                                    Bulma.levelItem [
                                        Bulma.title [
                                            color.hasTextWhite
                                            prop.text "Over time evolution of electricity price"
                                        ]
                                    ]
                                ]
                            ]

                            Bulma.field.div [
                                field.isGrouped
                                prop.children [
                                    Bulma.control.div [
                                        prop.style [
                                            style.display.flex
                                            style.alignItems.center
                                            style.marginRight 15
                                        ]
                                        prop.children [
                                            Html.span [
                                                prop.text "From"
                                                prop.style [
                                                    style.fontWeight.bold
                                                    style.fontSize (length.em 1.0)
                                                    style.marginRight 8
                                                    style.color "#e5e7eb"
                                                ]
                                            ]
                                            Bulma.input.date [
                                                prop.value model.PriceStartDate
                                                prop.style [
                                                    style.backgroundColor "#020617"
                                                    style.color "#e5e7eb"
                                                    style.border(1, borderStyle.solid, "#1f2937")
                                                ]
                                                prop.onChange (PriceStartChanged >> dispatch)
                                            ]
                                        ]
                                    ]
                                    Bulma.control.div [
                                        prop.style [
                                            style.display.flex
                                            style.alignItems.center
                                            style.marginRight 15
                                        ]
                                        prop.children [
                                            Html.span [
                                                prop.text "To"
                                                prop.style [
                                                    style.fontWeight.bold
                                                    style.fontSize (length.em 1.0)
                                                    style.marginRight 8
                                                    style.color "#e5e7eb"
                                                ]
                                            ]
                                            Bulma.input.date [
                                                prop.value model.PriceEndDate
                                                prop.style [
                                                    style.backgroundColor "#020617"
                                                    style.color "#e5e7eb"
                                                    style.border(1, borderStyle.solid, "#1f2937")
                                                ]
                                                prop.onChange (PriceEndChanged >> dispatch)
                                            ]
                                        ]
                                    ]
                                    Bulma.control.div [
                                        Bulma.button.a [
                                            color.hasTextWhite
                                            if model.ServerState = Loading then button.isLoading
                                            prop.style [
                                                style.fontSize (length.em 1.0)
                                                style.fontWeight.bold
                                                style.backgroundImage "linear-gradient(135deg,#6366f1,#f97316)"
                                                style.borderRadius 999
                                                style.border(0, borderStyle.none, "transparent")
                                            ]
                                            prop.text "Load prices & temperatures"
                                            prop.onClick (fun _ -> dispatch LoadPriceRange)
                                        ]
                                    ]
                                ]
                            ]

                            match model.PriceSeries with
                            | Some series when series.Length > 0 ->
                                energyHistoryWidget series
                            | _ ->
                                Html.p [
                                    prop.style [ style.color "#e5e7eb" ]
                                    prop.text "Choose a date range and click \"Load prices & temperatures\" to see the charts."
                                ]
                        ]
                    ]
                ]
            ]

            // Historical temperatures
            Bulma.section [
                prop.style [ style.marginTop 20 ]
                prop.children [
                    Bulma.box [
                        prop.style [
                            style.boxShadow(0, 16, 40, "rgba(15,23,42,0.7)")
                            style.borderRadius 16
                            style.backgroundColor "rgba(15,23,42,0.9)"
                            style.border(1, borderStyle.solid, "#1f2937")
                        ]
                        prop.children [
                            Bulma.level [
                                Bulma.levelLeft [
                                    Bulma.levelItem [
                                        Bulma.title [
                                            color.hasTextWhite
                                            prop.text "Over time evolution of temperature (Tallinn)"
                                        ]
                                    ]
                                ]
                            ]

                            match model.WeatherHistory with
                            | Some series when series.Length > 0 ->
                                temperatureHistoryWidget series
                            | _ ->
                                Html.p [
                                    prop.style [ style.color "#e5e7eb" ]
                                    prop.text "Load prices & temperatures to display historical temperature for Tallinn."
                                ]
                        ]
                    ]
                ]
            ]

            // Correlation price / weather
            Bulma.section [
                prop.style [ style.marginTop 20; style.marginBottom 30 ]
                prop.children [
                    Bulma.box [
                        prop.style [
                            style.boxShadow(0, 16, 40, "rgba(15,23,42,0.7)")
                            style.borderRadius 16
                            style.backgroundColor "rgba(15,23,42,0.9)"
                            style.border(1, borderStyle.solid, "#1f2937")
                        ]
                        prop.children [
                            Bulma.title [
                                color.hasTextWhite
                                prop.text "Correlation: electricity price vs temperature"
                            ]
                            match model.CorrelatedSeries with
                            | Some series when series.Length > 0 ->
                                priceWeatherCorrelationWidget series
                            | _ ->
                                Html.p [
                                    prop.style [ style.color "#e5e7eb" ]
                                    prop.text "Load both price range and weather data to see the correlation."
                                ]
                        ]
                    ]
                ]
            ]

            match model.Error with
            | Some err ->
                Bulma.section [
                    Bulma.notification [
                        color.isDanger
                        prop.text err
                    ]
                ]
            | None -> Html.none
        ]
    ]