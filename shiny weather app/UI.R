library(shiny)
library(shinydashboard)
library(leaflet)
library(DT)

ui <- dashboardPage(
  skin = "blue",  
  dashboardHeader(
    title = tags$div(
      style = "white-space: nowrap; overflow: hidden;",
      tags$span(icon("cloud-sun"), style = "margin-right: 5px;"),
      tags$strong("Thông tin thời tiết theo địa điểm")
    ),
    titleWidth = 400
  ),
  
  dashboardSidebar(
    width = 250,
    sidebarMenu(
      id = "tabs",
      
      textInput("location_input", "🔍 Nhập tên địa điểm:",
                placeholder = "Ví dụ: Hà Nội, Hồ Chí Minh, Tokyo"),
      actionButton("search_btn", "Tìm kiếm", icon = icon("search")),
      br(), br(),
      
      menuItem("Thời tiết hiện tại", tabName = "current", icon = icon("map-marker-alt")),
      menuItem("Dự báo 5 ngày tới", tabName = "forecast", icon = icon("calendar-alt")),
      menuItem("Phân tích theo thời gian", tabName = "analysis", icon = icon("chart-line")),
      
      conditionalPanel(
        condition = "input.tabs == 'analysis'",
        selectInput("weather_param", "📊 Chọn tham số:", 
                    choices = c("Nhiệt độ" = "temp",
                                "Cảm giác như" = "feels_like",
                                "Nhiệt độ thấp nhất" = "temp_min",
                                "Nhiệt độ cao nhất" = "temp_max",
                                "Áp suất" = "pressure",
                                "Áp suất mực nước biển" = "sea_level",
                                "Áp suất mặt đất" = "grnd_level",
                                "Độ ẩm" = "humidity",
                                "Tốc độ gió" = "speed",
                                "Hướng gió" = "deg"))
      )
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        /* Nền tổng thể */
        body {
          background-color: #e6f7ff;
        }

        /* Nền sidebar (menu bên trái) xanh đậm hơn */
        .skin-blue .main-sidebar {
          background-color: #2b6777 !important;
        }

        /* Màu tiêu đề sidebar */
        .skin-blue .main-sidebar .sidebar .sidebar-menu > li.header {
          color: #ffffff;
          background: #2b6777;
        }

        /* Màu item được chọn */
        .skin-blue .main-sidebar .sidebar .sidebar-menu > li.active > a {
          background-color: #4ca1af !important;
          color: white !important;
        }

        /* Di chuyển nút menu toggle về bên trái */
        .main-header .sidebar-toggle {
          float: left;
          margin-left: 10px;
          margin-right: 10px;
        }

        /* Căn lề logo để không bị đè */
        .main-header .logo {
          text-align: left;
          padding-left: 45px;
        }

        /* Hộp thời tiết */
        #weather_box {
          background-color: #cceeff;
          border: 2px solid #3399ff;
          border-radius: 10px;
          padding: 10px 15px;
          margin-top: 10px;
          font-size: 16px;
          max-width: 600px;
        }

        /* Khung box */
        .box {
          border-radius: 10px;
          box-shadow: 2px 2px 5px rgba(0,0,0,0.1);
        }
      "))
    ),
    
    tabItems(
      tabItem("current",
              leafletOutput("mymap", height = "350px"),
              br(),
              div(id = "weather_box", htmlOutput("weather_info"))
      ),
      
      tabItem("forecast",
              br(),
              DTOutput("forecast_info")
      ),
      
      tabItem("analysis",
              br(),
              plotOutput("trend_plot"),
              br(),
              tags$h4("Biểu đồ tương quan giữa Nhiệt độ và Độ ẩm"),
              plotOutput("scatter_plot")
      )
    )
  )
)
