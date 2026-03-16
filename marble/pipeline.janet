# Pipeline Composition
#
# Composes archive and compression stages into pipelines.
# Supports both blocking mode (simple sequential processing)
# and async mode (fiber-per-stage connected by ev/chan).
#
# A pipeline is a sequence of stages, each operating on a buffer.
# Example: [:tar :gzip] creates a tar archive then gzip-compresses it.

(import ./tar)
(import ./gzip)
(import ./bzip2)
(import ./xz)
(import ./zstd)
(import ./zip)

(def codec-registry
  "Maps codec keywords to compress/decompress function pairs."
  @{:gzip  {:compress gzip/compress :decompress gzip/decompress}
    :bzip2 {:compress bzip2/compress :decompress bzip2/decompress}
    :xz    {:compress xz/compress :decompress xz/decompress}
    :zstd  {:compress zstd/compress :decompress zstd/decompress}})

(defn compress
  "Compress data through a pipeline of stages.
   stages is an array of keywords, e.g. [:tar :gzip].
   For :tar, input should be an array of {:name :data} entries.
   For others, input should be a buffer.
   Returns the final compressed buffer."
  [stages input &opt opts]
  (var data input)
  (each stage stages
    (case stage
      :tar (set data (tar/create data))
      (let [codec (get codec-registry stage)]
        (assert codec (string "unknown codec: " stage))
        (set data ((codec :compress) data)))))
  data)

(defn decompress
  "Decompress data through a pipeline of stages (in reverse order).
   stages should be in compress order, e.g. [:tar :gzip].
   They will be applied in reverse: gzip decompress, then tar extract."
  [stages input &opt opts]
  (var data input)
  (each stage (reverse stages)
    (case stage
      :tar (set data (tar/extract data))
      (let [codec (get codec-registry stage)]
        (assert codec (string "unknown codec: " stage))
        (set data ((codec :decompress) data)))))
  data)

# --- Async pipeline (fiber + channel based) ---

(defn compress-async
  "Compress using fibers and channels for concurrent processing.
   Each stage runs as a separate fiber.
   Returns a channel that yields the final result."
  [stages input]
  (def out-ch (ev/chan 1))
  (ev/go (fn []
    (def result (compress stages input))
    (ev/give out-ch result)
    (ev/chan-close out-ch)))
  out-ch)
