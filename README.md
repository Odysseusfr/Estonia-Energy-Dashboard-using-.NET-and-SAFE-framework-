# Estonia Energy Dashboard — SAFE Stack Application

This project is a complete **SAFE Stack** application written in F#, designed to provide real-time and historical insights into Estonia’s electricity system.
It includes:

* Current electricity price (Elering API)
* Price evolution over a selectable date range
* Grid system status (production, consumption, frequency, etc.)
* Historical temperature data for Tallinn (Ilmateenistus API)
* Correlation chart between electricity price and temperature
* A **backend with intelligent caching** to prevent API overload
* A modern **frontend** using Elmish, React, Recharts, and Bulma

This application significantly expands the original SAFE Dojo, forming a well-structured example suitable for a real project.

---

## Screenshots

### Main dashboard & overview

![Estonia Energy Dashboard overview](images/Overview.png)

### Electricity price over time

![Electricity price evolution chart](images/Electricity&#32;Price.png)

### Correlation between electricity price and temperature

![Correlation price vs temperature chart](images/Correlation.png)

---
# 1. Prerequisites

Before running the application, install the following:

### Required tools

* **.NET SDK 8.0**
  [https://dotnet.microsoft.com/en-us/download/dotnet/8.0](https://dotnet.microsoft.com/en-us/download/dotnet/8.0)

* **Node LTS**
  Required for Fable, React, Webpack
  [https://nodejs.org/en/download/](https://nodejs.org/en/download/)

### Restore .NET local tools (first run only)

```bash
dotnet tool restore
```

### Start the application in watch mode

```bash
dotnet run
```

Then open:
**[http://localhost:8080](http://localhost:8080)**

---

# 2. Project Architecture

The project follows the standard SAFE structure:

```
src/
 ├── Client/               --> Frontend (Elmish + Fable + React)
 │    └─ Index.fs          --> Main UI code: Model, Update, View, charts, widgets
 ├── Server/               --> Backend (F# + ASP.NET + Fable.Remoting)
 │    └─ DataAccess.fs     --> All API logic + caching + data mapping
 └── Shared/               --> Shared types between client and server
```

---

# 3. Dependencies and Their Purpose

## Backend (Server)

| Package / Namespace       | Purpose                                              |
| ------------------------- | ---------------------------------------------------- |
| **FSharp.Data**           | JSON Type Providers + HTTP requests                  |
| **Fable.Remoting.Server** | Exposes a strongly typed RPC API to the Fable client |
| **ConcurrentDictionary**  | In-memory caching for API results                    |
| **System.Globalization**  | Normalizing temperature data from strings            |
| **TimeZoneInfo**          | Consistent conversion from UTC → Europe/Tallinn      |

### Backend Features Added in Your Application

* **Advanced caching strategy**

  | Data                    | TTL        |
  | ----------------------- | ---------- |
  | Current price           | 5 minutes  |
  | Price ranges            | 30 minutes |
  | System status           | 15 seconds |
  | Tallinn weather history | 6 hours    |

* **Robust handling of inconsistent JSON**
  Weather API returns temperatures as `"6,9"` → parsed safely into `float`.

* **Use of JSON Type Providers** for strongly typed access and compile-time validation.

* **UTC → Local (Estonia) conversion** for all timestamps.

---

## Frontend (Client)

| Package / Library         | Purpose                              |
| ------------------------- | ------------------------------------ |
| **Fable**                 | Compiles F# to JavaScript            |
| **Elmish**                | MVU architecture (Model-View-Update) |
| **Feliz**                 | F# DSL for React components          |
| **Feliz.Bulma**           | Styling and layout                   |
| **Feliz.Recharts**        | Interactive charts                   |
| **Fable.Remoting.Client** | Type-safe calls to backend API       |

### UI Features Implemented

* Custom dark-themed dashboard
* KPI widgets with gradients and shadows
* Multiple Recharts graphs (price, temperature, correlation)
* Modern navbar and hero layouts
* Responsive design and styled tables

---

# 4. High-Level Logic Overview

### Backend Workflow

1. **Client calls Fable.Remoting endpoint**
   e.g. `GetEnergy()`, `GetEnergyRange()`, `GetSystemLatest()`, `GetTallinnWeatherHistory()`

2. **Server checks cache**

   * If data is fresh → returns cached data
   * If expired → fetches from external API

3. **API response → strongly typed parsing**
   Using FSharp.Data Type Providers

4. **Normalize & enrich data**

   * Convert timestamps
   * Parse temperatures
   * Build domain types (EnergyPricePoint, WeatherForecastPoint, etc.)

5. **Return to client**

---

### Frontend Workflow (Elmish)

* `Model` holds all state: price series, weather series, correlated data, errors, spinner state…
* `Msg` defines user or async events.
* `update` orchestrates:

  * API calls
  * Error handling
  * Re-computing correlation series
* `view` is a functional React tree built with Feliz + Bulma.
* Charts are rendered using **Feliz.Recharts**.

---

# 5. Running the Application

Start in development mode:

```bash
dotnet run
```

Then navigate to:

```
http://localhost:8080
```

The dashboard supports:

* Auto-refresh of real-time data
* Date selection for historical queries
* Live rendering of charts
* Inspection of correlation between weather and energy prices

---

# 6. Building a Production Bundle

```bash
dotnet run -- Bundle
```

This generates optimized JS/CSS and a publishable backend.

---

# 7. Deployment Instructions (Optional)

If deploying to Azure:

Prerequisite:

* Install Azure CLI: [https://learn.microsoft.com/en-us/cli/azure](https://learn.microsoft.com/en-us/cli/azure)

Login:

```
az login
```

Set your unique app name in `Build.fs`, then deploy:

```
dotnet run -- Azure
```

---

# 8. Documentation Resources

* SAFE Stack Documentation
  [https://safe-stack.github.io/docs/](https://safe-stack.github.io/docs/)

* Individual components:

  * Saturn: [https://saturnframework.org/](https://saturnframework.org/)
  * Fable: [https://fable.io](https://fable.io)
  * Elmish: [https://elmish.github.io/elmish/](https://elmish.github.io/elmish/)
  * Bulma: [https://bulma.io](https://bulma.io)
  * Recharts (JS): [https://recharts.org/en-US/](https://recharts.org/en-US/)