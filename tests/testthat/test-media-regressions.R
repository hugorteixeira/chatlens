test_that("aliases remain unique beyond the original pool", {
  people <- paste("Participant", seq_len(125))
  aliases <- chatlens:::.clh_suggest_aliases(people)
  expect_length(unique(aliases), length(people))
  expect_identical(aliases, chatlens:::.clh_suggest_aliases(people))
})

test_that("audio content and configuration isolate same-named recordings", {
  cache <- tempfile("audio_versions_")
  dir.create(cache)
  on.exit(unlink(cache, recursive = TRUE), add = TRUE)
  paths <- file.path(cache, c("a", "b"), "AUDIO.mp3")
  for (i in seq_along(paths)) {
    dir.create(dirname(paths[i]))
    writeLines(paste("recording", i), paths[i])
  }
  df <- data.frame(message_id = 1:2, sender = c("A", "B"), text = "audio",
    timestamp = as.POSIXct("2025-01-01", tz = "UTC"),
    attachment = "AUDIO.mp3", attachment_type = "audio",
    attachment_path = paths, attachment_key = paste0("path:", paths))
  df$attachments <- as.list(df$attachment)
  df$attachment_types <- as.list(df$attachment_type)
  df$attachment_paths <- as.list(paths)
  df$attachment_keys <- as.list(df$attachment_key)
  df$attachment_statuses <- list("present", "present")
  chat <- chatlens:::.clh_new_chat(df, chat_key = "versions", zip_id = "zip")
  calls <- 0L
  testthat::local_mocked_bindings(gen_stt = function(audio, model, ...) {
    calls <<- calls + 1L
    paste(readLines(audio), model)
  }, .package = "genflow")
  run <- function(model = "model-a", ...) cl_chat_transcribe_audio(chat,
    model = model, cache_dir = cache, verbose = FALSE, ...)
  first <- run()
  expect_equal(calls, 2L)
  expect_equal(first$audio_transcript, c("recording 1 model-a", "recording 2 model-a"))
  run()
  expect_equal(calls, 2L)
  second <- run("model-b")
  expect_equal(calls, 4L)
  expect_equal(second$audio_transcript, c("recording 1 model-b", "recording 2 model-b"))
  run()
  expect_equal(calls, 4L)
  run(language = "pt")
  expect_equal(calls, 6L)
  writeLines("changed audio", paths[1])
  run()
  expect_equal(calls, 7L)
  transcripts <- list.files(file.path(cache, "whatsapp", "chats", "versions", "audio_transcripts"),
    pattern = "\\.txt$", recursive = TRUE)
  expect_length(transcripts, 7L)
})

test_that("ffmpeg receives shell metacharacters as quoted filename arguments", {
  input <- tempfile("audio_", fileext = "'$(not-a-command).ogg")
  output <- tempfile("audio_", fileext = ".mp3")
  writeLines("audio", input)
  on.exit(unlink(input), add = TRUE)
  received <- NULL
  testthat::local_mocked_bindings(.clh_ffmpeg_path = function() "/usr/bin/ffmpeg", .package = "chatlens")
  testthat::local_mocked_bindings(
    system2 = function(command, args, ...) {
      received <<- args
      0L
    }, .package = "base")
  chatlens:::.clh_convert_audio_mp3(input, output)
  expect_identical(received, c("-nostdin", "-y", "-i", shQuote(input), shQuote(output)))
})
