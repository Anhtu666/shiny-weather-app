library(shiny)
library(leaflet)
library(httr)
library(jsonlite)
library(DT)
library(ggplot2)
library(lubridate)

# Khóa API để truy xuất dữ liệu từ OpenWeatherMap
api_key <- ""

server <- function(input, output, session) {
  # Biến lưu thông tin địa điểm được chọn (tọa độ và tên)
  selected_location <- reactiveValues(lat = NULL, lon = NULL, name = NULL)
  
  # Lưu dữ liệu thô về dự báo thời tiết để phân tích và vẽ biểu đồ
  forecast_raw <- reactiveVal(NULL)
  
  # Hiển thị bản đồ Leaflet mặc định ban đầu
  output$mymap <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      setView(lng = 105.8544, lat = 21.0285, zoom = 10)  # Hà Nội làm mặc định
  })
  
  # Hàm lấy thông tin thời tiết hiện tại tại tọa độ (lat, lon)
  get_weather_info <- function(lat, lon, place_name = NULL) {
    res <- GET("https://api.openweathermap.org/data/2.5/weather",
               query = list(lat = lat, lon = lon, appid = api_key, units = "metric", lang = "vi"))
    weather <- content(res, as = "parsed")
    
    # Nếu lấy dữ liệu thành công
    if (res$status_code == 200 && !is.null(weather$weather)) {
      desc <- weather$weather[[1]]$description
      temp <- weather$main$temp
      feel <- weather$main$feels_like
      humidity <- weather$main$humidity
      wind <- weather$wind$speed
      
      if (is.null(place_name)) place_name <- weather$name
      
      # Tạo nội dung HTML hiển thị thời tiết
      info <- paste0(
        "<b>📍 Thời tiết tại ", place_name, "</b><br>",
        "🌤 Trạng thái: ", desc, "<br>",
        "🌡 Nhiệt độ: ", temp, "°C (Cảm giác: ", feel, "°C)<br>",
        "💧 Độ ẩm: ", humidity, "%<br>",
        "💨 Gió: ", wind, " m/s"
      )
    } else {
      msg <- if (!is.null(weather$message)) weather$message else "Lỗi không xác định"
      info <- paste0("❌ Không thể lấy thông tin thời tiết.<br>Mã lỗi: ", res$status_code, "<br>", msg)
    }
    
    # Hiển thị thông tin thời tiết ra giao diện
    output$weather_info <- renderUI({ HTML(info) })
    
    # Cập nhật vị trí được chọn trên bản đồ
    leafletProxy("mymap") %>%
      setView(lng = lon, lat = lat, zoom = 10) %>%
      clearMarkers() %>%
      addMarkers(lng = lon, lat = lat, popup = place_name)
    
    # Lưu lại thông tin địa điểm được chọn
    selected_location$lat <- lat
    selected_location$lon <- lon
    selected_location$name <- place_name
    
    # Gọi hàm lấy dữ liệu dự báo thời tiết 5 ngày tới
    get_forecast_info(lat, lon)
  }
  
  # Hàm lấy thông tin dự báo thời tiết 5 ngày (mỗi 3 giờ)
  get_forecast_info <- function(lat, lon) {
    res <- GET("https://api.openweathermap.org/data/2.5/forecast",
               query = list(lat = lat, lon = lon, appid = api_key, units = "metric", lang = "vi"))
    data <- content(res, as = "parsed")
    
    # Nếu lỗi thì hiển thị thông báo
    if (res$status_code != 200 || is.null(data$list)) {
      output$forecast_info <- renderDT({
        datatable(data.frame(Thông_báo = "❌ Không thể lấy dữ liệu dự báo thời tiết."))
      })
      return()
    }
    
    # Dữ liệu dự báo mỗi 3 giờ
    forecasts <- data$list
    forecast_raw(forecasts)  # Lưu dữ liệu thô để dùng ở biểu đồ
    
    # Gom dữ liệu theo ngày
    forecast_by_day <- list()
    for (item in forecasts) {
      date <- as.Date(strsplit(item$dt_txt, " ")[[1]][1])
      key <- as.character(date)
      if (!key %in% names(forecast_by_day)) forecast_by_day[[key]] <- list()
      forecast_by_day[[key]][[length(forecast_by_day[[key]]) + 1]] <- item
    }
    
    # Tạo bảng tóm tắt mỗi ngày
    df <- data.frame(Ngày = character(), Trạng_thái = character(), Nhiệt_độ_tb = numeric(), Độ_ẩm_tb = numeric(), Gió_tb = numeric(), stringsAsFactors = FALSE)
    
    for (d in names(forecast_by_day)) {
      items <- forecast_by_day[[d]]
      temps <- sapply(items, function(x) x$main$temp)
      hums  <- sapply(items, function(x) x$main$humidity)
      winds <- sapply(items, function(x) x$wind$speed)
      descs <- sapply(items, function(x) x$weather[[1]]$description)
      
      df <- rbind(df, data.frame(
        Ngày = d,
        Trạng_thái = names(sort(table(descs), decreasing = TRUE))[1],  # Trạng thái thời tiết phổ biến nhất
        Nhiệt_độ_tb = round(mean(temps), 1),
        Độ_ẩm_tb = round(mean(hums), 1),
        Gió_tb = round(mean(winds), 1)
      ))
    }
    
    # Hiển thị bảng dữ liệu dự báo
    output$forecast_info <- renderDT({
      datatable(df, options = list(pageLength = 7, dom = 'tip'))
    })
  }
  
  # Bắt sự kiện click trên bản đồ
  observeEvent(input$mymap_click, {
    click <- input$mymap_click
    get_weather_info(click$lat, click$lng)
  })
  
  # Bắt sự kiện tìm kiếm địa điểm
  observeEvent(input$search_btn, {
    req(input$location_input)
    
    # Gọi API Nominatim để tìm tọa độ từ tên địa điểm
    geo_res <- GET("https://nominatim.openstreetmap.org/search",
                   query = list(q = input$location_input, format = "json", limit = 1),
                   user_agent("ShinyApp"))
    geo_data <- content(geo_res, as = "parsed")
    
    if (length(geo_data) > 0) {
      lat <- as.numeric(geo_data[[1]]$lat)
      lon <- as.numeric(geo_data[[1]]$lon)
      name <- geo_data[[1]]$display_name
      get_weather_info(lat, lon, name)
    } else {
      output$weather_info <- renderUI({
        HTML("❌ Không tìm thấy địa điểm.")
      })
      output$forecast_info <- renderDT({
        datatable(data.frame(Thông_báo = "❌ Không tìm thấy địa điểm."))
      })
    }
  })
  
  # Quan sát để cập nhật biểu đồ xu hướng khi thay đổi thông số thời tiết
  observe({
    req(forecast_raw(), selected_location$name, input$weather_param)
    
    forecasts <- forecast_raw()
    
    # Lấy dữ liệu tương ứng với thông số được chọn
    param_values <- sapply(forecasts, function(x) {
      value <- switch(input$weather_param,
                      "temp" = x$main$temp,
                      "feels_like" = x$main$feels_like,
                      "temp_min" = x$main$temp_min,
                      "temp_max" = x$main$temp_max,
                      "pressure" = x$main$pressure,
                      "sea_level" = x$main$sea_level %||% NA,
                      "grnd_level" = x$main$grnd_level %||% NA,
                      "humidity" = x$main$humidity,
                      "speed" = x$wind$speed,
                      "deg" = x$wind$deg,
                      NA)
      if (is.null(value)) NA else value
    })
    
    # Tạo dataframe cho biểu đồ
    df <- data.frame(
      Thời_gian = as.POSIXct(sapply(forecasts, function(x) x$dt_txt)),
      Giá_trị = param_values
    )
    
    # Nếu không có dữ liệu thì vẽ trắng
    if (nrow(df) == 0) {
      output$trend_plot <- renderPlot({
        plot.new()
        title("Không có dữ liệu để hiển thị.")
      })
      return()
    }
    
    # Tên trục y tương ứng với tham số
    y_label <- switch(input$weather_param,
                      "temp" = "Nhiệt độ (°C)",
                      "feels_like" = "Cảm giác như (°C)",
                      "temp_min" = "Nhiệt độ thấp nhất (°C)",
                      "temp_max" = "Nhiệt độ cao nhất (°C)",
                      "pressure" = "Áp suất không khí (hPa)",
                      "sea_level" = "Áp suất mực nước biển (hPa)",
                      "grnd_level" = "Áp suất mặt đất (hPa)",
                      "humidity" = "Độ ẩm (%)",
                      "speed" = "Tốc độ gió (m/s)",
                      "deg" = "Hướng gió (°)",
                      "Thông số")
    
    # Vẽ biểu đồ xu hướng
    p <- ggplot(df, aes(x = Thời_gian, y = Giá_trị)) +
      geom_line(color = "red") +
      geom_point(color = "black") +
      labs(
        title = paste0("Biểu đồ theo thời gian - ", selected_location$name),
        x = "Thời gian (mỗi 3 giờ)",
        y = y_label
      ) +
      scale_x_datetime(date_labels = "%d/%m", date_breaks = "1 day") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    
    output$trend_plot <- renderPlot({ p })
  })
  
  # Biểu đồ tương quan giữa Nhiệt độ và Độ ẩm
  observe({
    req(forecast_raw(), selected_location$name)
    
    forecasts <- forecast_raw()
    
    # Lấy dữ liệu nhiệt độ và độ ẩm
    temp_vals <- sapply(forecasts, function(x) x$main$temp)
    hum_vals  <- sapply(forecasts, function(x) x$main$humidity)
    
    df <- data.frame(
      Nhiệt_độ = temp_vals,
      Độ_ẩm = hum_vals
    )
    
    # Vẽ biểu đồ tương quan
    p <- ggplot(df, aes(x = Nhiệt_độ, y = Độ_ẩm)) +
      geom_point(color = "#0073e6", size = 3, alpha = 0.7) +
      geom_smooth(method = "lm", se = TRUE, color = "red", linetype = "dashed") +
      labs(
        title = paste0("Tương quan giữa Nhiệt độ và Độ ẩm - ", selected_location$name),
        x = "Nhiệt độ (°C)",
        y = "Độ ẩm (%)"
      ) +
      theme_minimal()
    
    output$scatter_plot <- renderPlot({ p })
  })
  
  
}
