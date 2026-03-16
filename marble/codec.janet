# Codec Protocol
#
# Every compressor/decompressor in marble implements this interface.
# A codec is a Janet table with these methods:
#
#   :init    (self &opt opts) → self     — allocate internal state
#   :feed    (self input-buf) → nil      — push input bytes into the codec
#   :drain   (self)           → buf|nil  — pull output bytes; nil if nothing ready
#   :finish  (self)           → nil      — signal EOF, flush remaining data
#   :close   (self)           → nil      — release resources
#   :reset   (self)           → self     — reset state for reuse
#
# Codecs are push-in, pull-out: feed pushes data in, drain pulls
# compressed/decompressed output out. Internal buffering handles
# block boundaries transparently.

(def codec-proto
  "Prototype table for codecs. Provides default implementations
   that subcodecs override."
  @{:state :idle
    :out-buf nil
    :init (fn [self &opt opts]
            (put self :state :ready)
            (put self :out-buf @"")
            self)
    :feed (fn [self buf]
            (error "codec :feed not implemented"))
    :drain (fn [self]
             (when-let [ob (self :out-buf)]
               (when (> (length ob) 0)
                 (let [result (buffer/slice ob)]
                   (buffer/clear ob)
                   result))))
    :finish (fn [self]
              (put self :state :done))
    :close (fn [self]
             (put self :out-buf nil)
             (put self :state :closed))
    :reset (fn [self]
             (put self :state :idle)
             (put self :out-buf nil)
             self)})

(defn make-codec
  "Create a new codec table inheriting from codec-proto,
   with overrides merged in."
  [overrides]
  (table/setproto (merge @{} overrides) codec-proto))

# --- Identity codec: passes data through unchanged. Useful for testing. ---

(def identity-codec-proto
  "Identity codec — output equals input. For testing pipelines."
  @{:feed (fn [self buf]
            (buffer/push (self :out-buf) buf))})

(defn identity-codec
  "Create an identity codec instance."
  []
  (let [c (make-codec identity-codec-proto)]
    (:init c)
    c))
