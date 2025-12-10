# 🌤️ Shiny Interactive Weather App

A powerful web application built with **R Shiny** for real-time and forecast weather data visualization. The app allows users to explore current weather conditions and 5-day trends for any location globally via an interactive map and analytical plots.

## ✨ Key Features

* **Interactive Mapping:** Use `leaflet` to click on any map location or search by city name to retrieve weather data instantly.
* **Current & 5-Day Forecast:** Displays current conditions and a detailed 5-day forecast, summarized by day.
* **Data Visualization:** Uses `ggplot2` to generate analytical plots:
    * **Time Series Trend:** Visualize the 5-day, 3-hour trend for key parameters (e.g., Temperature, Humidity, Wind Speed).
    * **Correlation Plot:** Analyze the relationship between Temperature and Humidity over the forecast period.
* **Data Source:** OpenWeatherMap API and Nominatim (Geocoding).

## 🛠 Tech Stack

* **R Shiny:** Core web application framework.
* **Data Retrieval:** `httr`, `jsonlite`.
* **Mapping:** `leaflet`.
* **Data Handling/Viz:** `DT`, `ggplot2`, `lubridate`
