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
          Price       : float option
          Temperature : float option }

    let private filterFromNow (getTime: 'a -> string) (series: 'a array) : 'a array =
        let now = DateTime.UtcNow
        let tmp =
            series
            |> Array.filter (fun p ->
                match DateTime.TryParse(getTime p) with
                | true, dt -> dt >= now
                | _ -> false)

        if tmp.Length > 0 then tmp else series

    let widget (title: string) (content: ReactElement list) =
        Bulma.box [
            prop.style [
                style.boxShadow(0, 1, "rgba(0,0,0,0.06)")
                style.border(2, borderStyle.dashed, "#d9e1ec")
                style.borderRadius 10
                style.backgroundColor "#ffffff"
            ]
            prop.children [
                Bulma.subtitle [
                    prop.style [
                        style.marginBottom 10
                        style.fontSize (length.em 1.2)
                    ]
                    prop.text title
                ]
                yield! content
            ]
        ]

    // --- KPI cards ---

    let private kpiTile (title:string) (value:string) (unitText:string) (bg:string) =
        Bulma.box [
            prop.style [
                style.backgroundColor bg
                style.color "#ffffff"
                style.borderRadius 10
                style.boxShadow(0, 4, "rgba(0,0,0,0.08)")
                style.padding 15
                style.height (length.px 120)
            ]
            prop.children [
                Html.p [
                    prop.style [
                        style.fontSize (length.em 0.9)
                        style.opacity 0.9
                        style.marginBottom 4
                    ]
                    prop.text title
                ]
                Html.p [
                    prop.style [
                        style.fontSize (length.em 1.8)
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
                            style.fontSize (length.em 0.8)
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
                    kpiTile "Electricity price" priceValue priceUnit "#1e88e5"
                ]
            ]
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "Production" prodValue "MW (Estonia)" "#43a047"
                ]
            ]
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "Consumption" consValue "MW (Estonia)" "#fb8c00"
                ]
            ]
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "Grid frequency" freqValue "Hz" "#8e24aa"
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
                    kpiTile "AC balance" acValue acUnit "#1565c0"
                ]
            ]
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "Renewable production" renewableValue renewableUnit "#2e7d32"
                ]
            ]
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "Solar production" solarValue solarUnit "#f9a825"
                ]
            ]
            Bulma.column [
                column.isOneQuarter
                prop.children [
                    kpiTile "Tallinn temperature" tempValue tempUnit "#1976d2"
                ]
            ]
        ]

    let energyWidget (energy: EnergyPricePoint) =
        widget "Current electricity price (Estonia)" [
            Bulma.table [
                table.isFullWidth
                table.isStriped
                prop.children [
                    Html.tbody [
                        Html.tr [
                            Html.th "Area"
                            Html.td energy.Area
                        ]
                        Html.tr [
                            Html.th "Time"
                            Html.td (energy.Time.ToString())
                        ]
                        Html.tr [
                            Html.th "Price"
                            Html.td (sprintf "%.2f €/MWh" energy.PriceEurPerMWh)
                        ]
                    ]
                ]
            ]
        ]

    let energyHistoryWidget (series: EnergyPricePoint array) =
        let filtered =
            series
            |> Array.sortBy (fun p -> p.Time)

        widget "Evolution of prices over time" [
            Recharts.responsiveContainer [
                responsiveContainer.height 350
                responsiveContainer.chart (
                    Recharts.lineChart [
                        lineChart.data filtered
                        lineChart.margin (10, 10, 10, 10)
                        lineChart.children [
                            Recharts.cartesianGrid [ cartesianGrid.strokeDasharray (3, 3) ]

                            Recharts.xAxis [
                                xAxis.dataKey (fun (p: EnergyPricePoint) -> p.Time)
                                xAxis.tickCount 8
                            ]

                            Recharts.yAxis [
                                yAxis.dataKey (fun (p: EnergyPricePoint) -> p.PriceEurPerMWh)
                            ]

                            Recharts.tooltip []

                            Recharts.line [
                                line.isAnimationActive true
                                line.monotone
                                line.dataKey (fun (p: EnergyPricePoint) -> p.PriceEurPerMWh)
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
                  Price       = p.Price
                  Temperature = p.Temperature })

        widget "Price vs temperature (Tallinn)" [
            Recharts.responsiveContainer [
                responsiveContainer.height 350
                responsiveContainer.chart (
                    Recharts.lineChart [
                        lineChart.data chartData
                        lineChart.margin (10, 10, 10, 10)
                        lineChart.children [
                            Recharts.cartesianGrid [ cartesianGrid.strokeDasharray (3, 3) ]

                            Recharts.xAxis [
                                xAxis.dataKey (fun (p: CorrChartPoint) -> p.Time)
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
                                line.name "Price (€/MWh)"
                                line.dataKey (fun (p: CorrChartPoint) ->
                                    p.Price |> Option.defaultValue Double.NaN)
                            ]

                            Recharts.line [
                                line.yAxisId "right"
                                line.monotone
                                line.name "Temperature (°C)"
                                line.dataKey (fun (p: CorrChartPoint) ->
                                    p.Temperature |> Option.defaultValue Double.NaN)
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
                responsiveContainer.height 350
                responsiveContainer.chart (
                    Recharts.lineChart [
                        lineChart.data filtered
                        lineChart.margin (10, 10, 10, 10)
                        lineChart.children [
                            Recharts.cartesianGrid [ cartesianGrid.strokeDasharray (3, 3) ]

                            Recharts.xAxis [
                                xAxis.dataKey (fun (p: WeatherForecastPoint) -> p.Time)
                                xAxis.tickCount 8
                            ]

                            Recharts.yAxis [
                                yAxis.dataKey (fun (p: WeatherForecastPoint) ->
                                    p.Temperature |> Option.defaultValue System.Double.NaN)
                            ]

                            Recharts.tooltip []

                            Recharts.line [
                                line.isAnimationActive true
                                line.monotone
                                line.dataKey (fun (p: WeatherForecastPoint) ->
                                    p.Temperature |> Option.defaultValue System.Double.NaN)
                                line.name "Temperature (°C)"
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
            style.backgroundColor "#0084ffff"
            style.minHeight (length.vh 8)
        ]
        prop.children [
            Bulma.navbarBrand.a [
                prop.children [
                    Bulma.navbarItem.div [
                        Bulma.title [
                            Html.span [
                                prop.style [
                                    style.color.white
                                    style.fontWeight.bold
                                ]
                                prop.text "Bonus Coursework | Estonia Energy Dashboard"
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
            style.backgroundColor "#dcf5f2ff"
            style.minHeight (length.vh 100)
        ]
        prop.children [
            navbar

            // Hero / intro
            Bulma.section [
                Bulma.box [
                    prop.style [
                        style.borderRadius 10
                        style.boxShadow(0, 10, "rgba(0,0,0,0.12)")
                        style.backgroundColor "#FF8C00"
                    ]
                    prop.children [
                        Bulma.title [
                            color.hasTextWhite
                            prop.text "Real-time electricity insights for Estonia"
                        ]
                        Bulma.subtitle [
                            color.hasTextWhite
                            prop.text "This dashboard monitors current prices, system balance and historical trends using Elering data."
                        ]
                    ]
                ]
            ]

            // Section 1 : overview
            Bulma.section [
                prop.style [ style.marginTop -50 ]
                prop.children [
                    Bulma.box [
                        prop.style [
                            style.boxShadow( 0, 8, "rgba(0, 20, 60, 0.12)")
                            style.borderRadius 8
                            style.backgroundColor "#FFFFFF"
                        ]
                        prop.children [
                            Bulma.level [
                                Bulma.levelLeft [
                                    Bulma.levelItem [
                                        Bulma.title [
                                            color.isDark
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
                                                style.fontSize (length.em 1.0)
                                                style.fontWeight.bold
                                                style.backgroundColor "#3388FF"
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

                            overviewTiles model
                            overviewTempTile model
                            Bulma.columns [
                                Bulma.column [
                                    column.isHalf
                                    prop.children [
                                        match model.CurrentPrice with
                                        | Some p -> energyWidget p
                                        | None -> Html.p "No price data yet."
                                    ]
                                ]
                            ]
                        ]
                    ]
                ]
            ]

            // Historical prices
            Bulma.section [
                prop.style [ style.marginTop -60 ]
                prop.children [
                    Bulma.box [
                        prop.style [
                            style.boxShadow(0, 8, "rgba(0, 20, 60, 0.12)")
                            style.borderRadius 8
                            style.backgroundColor "#FFFFFF"
                        ]
                        prop.children [
                            Bulma.level [
                                Bulma.levelLeft [
                                    Bulma.levelItem [
                                        Bulma.title [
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
                                                ]
                                            ]
                                            Bulma.input.date [
                                                prop.value model.PriceStartDate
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
                                                ]
                                            ]
                                            Bulma.input.date [
                                                prop.value model.PriceEndDate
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
                                                style.backgroundColor "#3388FF"
                                            ]
                                            prop.text "Load prices"
                                            prop.onClick (fun _ -> dispatch LoadPriceRange)
                                        ]
                                    ]
                                ]
                            ]

                            match model.PriceSeries with
                            | Some series when series.Length > 0 ->
                                energyHistoryWidget series
                            | _ ->
                                Html.p "Choose a date range and click \"Load prices\" to see the chart."
                        ]
                    ]
                ]
            ]
            // Historical temperatures
            Bulma.section [
                prop.style [ style.marginTop -60 ]
                prop.children [
                    Bulma.box [
                        prop.style [
                            style.boxShadow(0, 8, "rgba(0, 20, 60, 0.12)")
                            style.borderRadius 8
                            style.backgroundColor "#FFFFFF"
                        ]
                        prop.children [
                            Bulma.level [
                                Bulma.levelLeft [
                                    Bulma.levelItem [
                                        Bulma.title [
                                            prop.text "Over time evolution of temperature (Tallinn)"
                                        ]
                                    ]
                                ]
                            ]

                            match model.WeatherHistory with
                            | Some series when series.Length > 0 ->
                                temperatureHistoryWidget series
                            | _ ->
                                Html.p "Choose a date range and click \"Load prices\" to load temperature history for the same period."
                        ]
                    ]
                ]
            ]

            // Correlation price / weather
            Bulma.section [
                Bulma.box [
                    Bulma.title [ prop.text "Correlation: electricity price vs temperature" ]
                    match model.CorrelatedSeries with
                    | Some series when series.Length > 0 ->
                        priceWeatherCorrelationWidget series
                    | _ ->
                        Html.p "Load both price range and weather data to see the correlation."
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
