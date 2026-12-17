local({
  spec <- jsonlite::read_json(commandArgs(trailingOnly = TRUE)[1])
  .libPaths(c(spec$library, .libPaths()))
  testthat::local_mocked_bindings(POST = function(url, headers, ..., body, encode) {
    text <- "Transcrição sintética"
    if (spec$profile$service == "gemini") {
      stopifnot(endsWith(url, paste0("/", spec$profile$model, ":generateContent")),
        headers$headers[["x-goog-api-key"]] == "fake-key",
        body$contents[[1]]$parts[[1]]$inlineData$mimeType == "audio/mp3")
      content <- list(candidates = list(list(content = list(parts = list(list(text = text))))))
    } else {
      stopifnot(endsWith(url, "/audio/transcriptions"), body$model == spec$profile$model,
        headers$headers[["Authorization"]] == "Bearer other-fake",
        body$input_audio$format == "mp3")
      content <- list(text = text)
    }
    list(status = 200L, content = content)
  }, .package = "httr")
  source(spec$worker_path, local = TRUE)
})
