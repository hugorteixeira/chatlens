#!/usr/bin/env Rscript
# Run with the same pinned library as worker.R. Only selected, non-secret
# fields cross the JSON boundary. Never serialize Genflow's credentials table.
spec <- jsonlite::read_json(commandArgs(trailingOnly = TRUE)[1])
.libPaths(c(spec$library, .libPaths()))
directory <- Sys.getenv("CHATLENS_GENFLOW_MODELS_DIR", tools::R_user_dir("agent_models", "data"))
options(genflow.models_dir = directory)

registry <- function() {
  providers <- genflow::list_providers()
  fields <- genflow::gen_credentials(path = tempfile())$fields
  services <- lapply(seq_len(nrow(providers)), function(i) {
    p <- providers[i, ]
    id <- p$id
    caps <- genflow::gen_capabilities(id)
    text <- isTRUE(caps$modalities[["text"]])
    kinds <- c(if (text) "analysis",
      if (text && isTRUE(caps$adapter_features[["vision"]])) "image",
      if (isTRUE(caps$modalities[["stt"]])) "audio")
    # Catalog browsing is independent of the three Chatlens profile kinds.
    if (!length(kinds) && getNamespaceVersion("genflow") < "0.0.55") return(NULL)
    local <- id %in% c("ollama", "llamacpp", "local-openai", "local-native", "comfyui", "acestep") ||
      (p$kind == "custom" && grepl("^https?://(localhost|127\\.0\\.0\\.1|\\[::1\\])(:|/|$)", p$base_urls))
    vars <- fields[fields$provider == id, c("env", "kind", "required_group", "required_for_models")]
    list(id = id, label = p$label, local = local, custom = p$kind == "custom",
      kinds = as.list(kinds), refreshable = isTRUE(p$catalog_update), fields = vars)
  })
  list(version = as.character(getNamespaceVersion("genflow")), directory = directory,
    catalog_explorer = getNamespaceVersion("genflow") >= "0.0.55",
    providers = Filter(Negate(is.null), services))
}

use_tag <- function(kind) {
  switch(kind, analysis = "text.generate", image = "vision", audio = "audio.transcribe")
}

catalog_items <- function(service) {
  if (getNamespaceVersion("genflow") < "0.0.55") return(list(error = "catalog"))
  ids <- genflow::list_providers()$id
  rows <- genflow::gen_models(if (service == "*") ids else service, directory, include_tags = TRUE)
  # Send only public catalog coordinates and normalized tags. Files, raw
  # schemas, descriptions and provider credentials stay on the server.
  rows <- rows[rows$service %in% ids, , drop = FALSE]
  items <- data.frame(id = rows$model, service = rows$service, type = rows$type,
                      canonical_id = rows$canonical_id, confirmed = lengths(rows$tags) > 0L)
  for (key in c("tags", "operations", "pending_tags")) items[[key]] <- I(lapply(rows[[key]], as.list))
  list(items = items[order(items$service, tolower(items$id)), , drop = FALSE],
       manual = FALSE, excluded = list())
}

choices <- function(service, kind) {
  if (kind == "catalog") return(catalog_items(service))
  operation <- if (kind == "audio") "audio.transcribe" else "text.generate"
  inputs <- switch(kind, analysis = character(), image = "add_img", audio = "audio")
  rows <- genflow::gen_model_choices(service, operation, inputs, directory)
  if ("pending_tags" %in% names(rows)) {
    # The catalog owns service defaults, native inventory and route decisions.
    # Only an explicit pending tag permits an unverified selection.
    requested <- use_tag(kind)
    confirmed <- rows$compatible %in% TRUE & rows$needs_inputs %in% FALSE
    pending <- is.na(rows$compatible) & vapply(rows$pending_tags, function(tags) requested %in% tags, logical(1))
    return(choice_items(rows, confirmed | pending, confirmed, isTRUE(attr(rows, "manual"))))
  }
  legacy_choices(rows, service, kind)
}

# Historical releases remain selectable for rollback and pinned workers.
legacy_choices <- function(rows, service, kind) {
  manual <- FALSE
  # Native workers take a managed STT filename, never a path from the browser.
  if (service == "local-native") {
    native <- genflow::gen_native_models(managed_only = TRUE)
    ids <- native$filename[native$modality %in% "stt"]
    rows <- data.frame(model = ids, type = rep("STT", length(ids)))
    keep <- confirmed <- rep(TRUE, nrow(rows))
  } else if (service %in% c("assemblyai", "voicegain", "cloudflare", "local-openai")) {
    id <- switch(service, cloudflare = "whisper", "local-openai" = {
      model <- Sys.getenv("GENFLOW_STT_MODEL")
      if (!nzchar(model)) model <- genflow::gen_local_config()$stt_server_model
      if (length(model) && nzchar(model)) model else "local-model"
    }, "default")
    rows <- data.frame(model = id, type = "STT")
    keep <- confirmed <- TRUE
    manual <- service == "local-openai"
  } else if (service == "openai" && all(c("compatible", "capability_tags") %in% names(rows))) {
    # NA preserves manual use of new IDs without advertising a capability.
    # A known mismatch must stay out of both the menu and manual registration.
    confirmed <- rows$compatible %in% TRUE & rows$needs_inputs %in% FALSE
    pending <- is.na(rows$compatible) & rows$type == "Chat" & kind != "audio"
    keep <- confirmed | pending
    manual <- TRUE
  } else if ("compatible" %in% names(rows)) {
    keep <- confirmed <- rows$compatible %in% TRUE & rows$needs_inputs %in% FALSE
  } else {
    # Some adapters publish coarse categories instead of per-model routes.
    speech <- grepl("whisper|transcrib|speech-to-text|(^|[-_/])asr", rows$model, ignore.case = TRUE)
    # Some catalogs label every member of a family as Vision, even its
    # speech synthesis, transcription and real-time variants.
    other <- grepl("(^|[-_/])(tts|text-to-speech|audio|realtime|moderation|embedding|rerank)([-_/]|$)",
      rows$model, ignore.case = TRUE)
    text <- !speech & !other
    keep <- switch(kind,
      analysis = rows$type %in% c("Chat", "Vision", "Completion", "Text", "Code") & text,
      image = rows$type %in% c("Vision", "Chat") & text,
      audio = rows$type == "STT" | speech)
    confirmed <- if (kind == "image") rows$type == "Vision" else keep
    manual <- TRUE
  }
  choice_items(rows, keep, confirmed, manual)
}

choice_items <- function(rows, keep, confirmed, manual) {
  ok <- keep %in% TRUE & !is.na(rows$model) & nzchar(rows$model) & nchar(rows$model) <= 160L
  items <- data.frame(id = rows$model[ok], type = rows$type[ok], confirmed = confirmed[ok])
  if ("capability_tags" %in% names(rows)) items$tags <- I(lapply(rows$capability_tags[ok], as.list))
  items <- items[!duplicated(items$id), , drop = FALSE]
  list(items = items[order(tolower(items$id)), , drop = FALSE], manual = manual,
    excluded = as.list(unique(rows$model[!ok & rows$type != "Unknown"])))
}

main <- function() {
  required <- c("list_providers", "gen_capabilities", "gen_credentials",
    "gen_model_choices", "gen_update_models", "gen_native_models", "gen_local_config")
  if (!requireNamespace("genflow", lib.loc = spec$library, quietly = TRUE) ||
      !all(required %in% getNamespaceExports("genflow"))) return(list(error = "version"))
  if (spec$action == "registry") return(registry())
  if (spec$action == "choices") return(choices(spec$service, spec$kind))
  if (spec$action == "validate") {
    record <- genflow::gen_capabilities(spec$service, spec$model)$model_record
    tag <- use_tag(spec$kind)
    if (!is.null(record$operations) && length(record$tags)) {
      operation <- if (spec$kind == "audio") "audio.transcribe" else "text.generate"
      inputs <- switch(spec$kind, analysis = character(), image = "add_img", audio = "audio")
      match <- genflow::gen_model_match(spec$service, spec$model, operation, inputs, directory = directory)
      return(list(allowed = isTRUE(match$compatible) || tag %in% record$pending))
    }
    return(list(allowed = !length(record$tags) || tag %in% c(record$tags, record$pending)))
  }
  if (spec$action == "refresh") {
    result <- genflow::gen_update_models(provider = spec$service, directory = directory,
      verbose = FALSE, fail_on_error = TRUE)
    if (!spec$service %in% attr(result, "updated_providers")) return(list(error = "refresh"))
    return(list(updated = TRUE))
  }
  stop("Unknown catalog operation")
}

result <- tryCatch(main(), error = function(e) {
  # Provider errors may include a URL, headers or the response body.
  code <- if (is.list(e$diagnostic)) e$diagnostic$code else NULL
  list(error = if (isTRUE(code %in% c("missing_api_key", "credentials_missing", "authentication_failed"))) "credentials" else spec$action)
})
jsonlite::write_json(result, spec$output, dataframe = "rows", auto_unbox = TRUE, null = "null", na = "null")
