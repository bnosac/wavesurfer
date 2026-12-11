## install.packages(c("bslib", "reactable"))
## remotes::install_github("bnosac/audio.whisper")
## remotes::install_github("bnosac/wavesurfer")
library(shiny)
library(bslib)
library(reactable)
library(wavesurfer)
library(audio.whisper)

# Shiny app which transcribes an audio file with audio.whisper and shows the audio next to the
# transcription segments. Each segment has a button which starts playing the audio from that segment onwards.
#   shiny::runApp(system.file("app", "whisper.R", package = "wavesurfer"))

# Download (only the first time) the audio file and the whisper model to the cache folder
cache <- tools::R_user_dir("wavesurfer", which = "cache")
dir.create(cache, showWarnings = FALSE, recursive = TRUE)
audio <- file.path(cache, "example.wav")
download.file("https://github.com/jwijffels/example/raw/main/example.wav", destfile = audio, mode = "wb")
shiny::addResourcePath("audio", cache)
model_name <- "base.en"

# accent colour of the app: buttons, waveform and highlighted segment
accent <- "#0E7C86"

# convert whisper timestamps "HH:MM:SS.mmm" to seconds
to_seconds <- function(x) {
  x <- strsplit(x, ":", fixed = TRUE)
  vapply(x, function(hms) sum(as.numeric(hms) * c(3600, 60, 1)), numeric(1))
}
format_time <- function(seconds) {
  sprintf("%d:%04.1f", as.integer(seconds %/% 60), seconds %% 60)
}

# Transcribe the audio when the app starts and save the segments in an rds file;
# if that file already exists, the segments are read from it instead
segments_file <- file.path(cache, paste0(tools::file_path_sans_ext(basename(audio)), "-", model_name, ".rds"))
if (file.exists(segments_file)) {
  segments <- readRDS(segments_file)
} else {
  model_file <- whisper_download_model(model_name, model_dir = cache)$file_model
  model <- whisper(model_file)
  x <- predict(model, newdata = audio, language = "en")
  segments <- data.frame(segment = x$data$segment,
                         start = to_seconds(x$data$from),
                         end = to_seconds(x$data$to),
                         text = trimws(x$data$text),
                         stringsAsFactors = FALSE)
  saveRDS(segments, segments_file)
}

css <- "
.wave-box { background: var(--bs-tertiary-bg); border-radius: .5rem; padding: .5rem; }
.segments .rt-tr.active { background-color: rgba(14, 124, 134, .15); }
.segments .time { font-variant-numeric: tabular-nums; white-space: nowrap; color: var(--bs-secondary-color); }
"

# a click on a segment button tells R which segment to play;
# while playing, highlight the segment which is being heard (input my_ws_current_time is set by the widget)
js <- "
function playSegment(i) {
  Shiny.setInputValue('play_segment', i, {priority: 'event'});
}
$(document).on('shiny:inputchanged', function(e) {
  if (e.name !== 'my_ws_current_time') return;
  var t = e.value;
  document.querySelectorAll('.segments button[data-start]').forEach(function(btn) {
    var row = btn.closest('.rt-tr');
    var active = t >= parseFloat(btn.dataset.start) && t < parseFloat(btn.dataset.end);
    if (active && !row.classList.contains('active')) {
      row.scrollIntoView({block: 'nearest', behavior: 'smooth'});
    }
    row.classList.toggle('active', active);
  });
});
"

ui <- page_fillable(
  title = "Transcribe with whisper",
  theme = bs_theme(version = 5, preset = "shiny", primary = accent),
  tags$head(tags$style(HTML(css)), tags$script(HTML(js))),
  h4(icon("wave-square"), "Transcribe with whisper"),
  card(
    fill = FALSE,
    card_header(class = "d-flex justify-content-between align-items-center",
                tags$span(basename(audio)),
                tags$span(
                  actionButton("play", "Play / Pause", icon = icon("play"), class = "btn-sm btn-primary"),
                  actionButton("stop", "Stop", icon = icon("stop"), class = "btn-sm btn-outline-secondary"))),
    div(class = "wave-box", wavesurferOutput("my_ws", height = "128px"))
  ),
  card(
    card_header(sprintf("Transcription segments (whisper %s)", model_name)),
    reactableOutput("segments")
  )
)

server <- function(input, output, session) {

  # show the audio with each transcription segment as a region
  output$my_ws <- renderWavesurfer({
    x <- segments
    annotations <- data.frame(region_id = paste0("segment-", x$segment),
                              start = x$start, end = x$end, label = "",
                              color = rep(c("rgba(14, 124, 134, 0.10)", "rgba(14, 124, 134, 0.22)"), length.out = nrow(x)))
    wavesurfer("audio/example.wav", #annotations = annotations,
               waveColor = "#9BB8BB", progressColor = accent, cursorColor = accent, minPxPerSec = 50) %>%
      ws_timeline()
  })

  # one row per segment, the button in the first column plays that segment
  output$segments <- renderReactable({
    x <- segments
    x$play <- seq_len(nrow(x))
    x$time <- sprintf("%s - %s", format_time(x$start), format_time(x$end))
    reactable(x[, c("play", "time", "text", "start", "end")],
              class = "segments", pagination = FALSE, height = "100%", searchable = TRUE,
              highlight = TRUE, compact = TRUE, sortable = FALSE,
              columns = list(
                play = colDef(name = "", width = 55, cell = function(i) {
                  tags$button(class = "btn btn-sm btn-outline-primary", title = "Play from this segment",
                              `data-start` = x$start[i], `data-end` = x$end[i],
                              onclick = sprintf("playSegment(%d)", i), icon("play"))
                }),
                time = colDef(name = "Time", width = 130, class = "time"),
                text = colDef(name = "Text", minWidth = 300),
                start = colDef(show = FALSE),
                end = colDef(show = FALSE)))
  })

  # navigate to the clicked segment and continue playing from there
  observeEvent(input$play_segment, {
    x <- segments
    i <- input$play_segment
    ws_play("my_ws", start = x$start[i])
  })
  observeEvent(input$play, ws_play_pause("my_ws"))
  observeEvent(input$stop, ws_stop("my_ws"))
}

shinyApp(ui = ui, server = server)
