library(shiny)
library(wavesurfer)
library(audio.tstt)

# Shiny app which records audio with the microphone and transcribes it offline with audio.tstt
#   remotes::install_github("bnosac/audio.tstt")
#   shiny::runApp(system.file("app", "transcribe.R", package = "wavesurfer"))
# The recording is sent from the browser to R as a 16 kHz mono 16-bit PCM WAV file,
# which is the format the tstt models need.

# Download (only the first time) and load the tstt models when the app starts,
# before any user connects, such that the server never has to download a model.
# The models are shared by all sessions.
# The models are put in the folder of the environment variable TRANSCRIBE_MODEL_DIR
# (the default model_dir of audio.tstt); if it is not set, in a cache folder of the user.
Sys.setenv(TRANSCRIBE_MODEL_DIR = tools::R_user_dir("wavesurfer", which = "cache"))
path <- tstt_download_model("tiny")
path <- tstt_download_model("accurate")
path <- tstt_download_model("cohere_nano")

ui <- fluidPage(
  titlePanel("Record and transcribe"),
  # wrap long lines of the transcription instead of showing a horizontal scrollbar
  tags$style(HTML("#transcription { white-space: pre-wrap; word-wrap: break-word; overflow-wrap: anywhere; overflow-x: hidden; }")),
  fluidRow(
    column(4, selectInput("model", "Model",
                          choices = c("tiny (English, 14 MB)" = "tiny",
                                      "accurate (English, 117 MB)" = "accurate",
                                      "cohere_nano (multilingual, 446 MB)" = "cohere_nano"),
                          selected = "cohere_nano")),
    column(4, conditionalPanel("input.model == 'cohere_nano'",
                               selectInput("language", "Language",
                                           choices = c("auto", "en", "nl", "fr", "de", "es", "it", "pt",
                                                       "pl", "el", "ar", "ja", "zh", "ko", "vi"))))
  ),
  wavesurferOutput("my_ws"),
  actionButton("start", "Record", icon = icon("microphone")),
  actionButton("stop", "Stop", icon = icon("stop")),
  textOutput("status", inline = TRUE),
  tags$hr(),
  tags$h4("Transcription"),
  verbatimTextOutput("transcription"),
  uiOutput("player")
)

server <- function(input, output, session) {

  output$my_ws <- renderWavesurfer({
    wavesurfer(waveColor = "#F8766D", progressColor = "#00BFC4") %>%
      ws_microphone(parameters = list(scrollingWaveform = TRUE))
  })

  observeEvent(input$start, ws_microphone_start("my_ws"))
  observeEvent(input$stop, ws_microphone_stop("my_ws"))

  output$status <- renderText({
    if (isTRUE(input$my_ws_is_recording)) "Recording ..." else ""
  })

  # input$my_ws_microphone is set when the recording is stopped:
  # a list with the path to the WAV file, its duration, sample rate, ...
  transcription <- eventReactive(input$my_ws_microphone, {
    rec <- input$my_ws_microphone
    model <- tstt(input$model)
    withProgress(message = "Transcribing", {
      predict(model, newdata = rec$datapath, language = input$language, threads = 2)
    })
  })

  output$transcription <- renderPrint({
    transcription()
  })

  # listen to the recording which was sent to R
  output$player <- renderUI({
    rec <- req(input$my_ws_microphone)
    tags$audio(controls = NA, src = sprintf("data:%s;base64,%s", rec$type,
               jsonlite::base64_enc(readBin(rec$datapath, "raw", file.size(rec$datapath)))))
  })
}

shinyApp(ui = ui, server = server)
