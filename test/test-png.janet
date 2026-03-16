(import ../marble/png)

(print "--- png tests ---")

# Grayscale gradient
(let [w 8 h 4 ch 1
      data @""
      _ (for y 0 h
          (for x 0 w
            (buffer/push-byte data (+ (* y 32) (* x 8)))))
      encoded (png/encode {:width w :height h :channels ch :data data})
      decoded (png/decode encoded)]
  (assert (= (decoded :width) w) "grayscale width")
  (assert (= (decoded :height) h) "grayscale height")
  (assert (= (decoded :channels) ch) "grayscale channels")
  (assert (= (string (decoded :data)) (string data)) "grayscale data round-trip")
  (printf "  grayscale %dx%d: %d -> %d bytes" w h (length data) (length encoded))
  (print "  png grayscale round-trip: OK"))

# RGB solid color
(let [w 4 h 4 ch 3
      data @""
      _ (for _ 0 (* w h)
          (buffer/push-byte data 255)   # R
          (buffer/push-byte data 0)     # G
          (buffer/push-byte data 128))  # B
      encoded (png/encode {:width w :height h :channels ch :data data})
      decoded (png/decode encoded)]
  (assert (= (string (decoded :data)) (string data)) "RGB data round-trip")
  (print "  png RGB solid color round-trip: OK"))

# RGBA with transparency
(let [w 2 h 2 ch 4
      data @"\xFF\x00\x00\xFF\x00\xFF\x00\x80\x00\x00\xFF\x40\xFF\xFF\xFF\x00"
      encoded (png/encode {:width w :height h :channels ch :data data})
      decoded (png/decode encoded)]
  (assert (= (string (decoded :data)) (string data)) "RGBA data round-trip")
  (print "  png RGBA round-trip: OK"))

# Larger image with gradient (tests filter effectiveness)
(let [w 32 h 32 ch 3
      data @""
      _ (for y 0 h
          (for x 0 w
            (buffer/push-byte data (% (* x 8) 256))    # R: horizontal gradient
            (buffer/push-byte data (% (* y 8) 256))    # G: vertical gradient
            (buffer/push-byte data 128)))               # B: constant
      encoded (png/encode {:width w :height h :channels ch :data data})
      decoded (png/decode encoded)]
  (assert (= (string (decoded :data)) (string data)) "gradient round-trip")
  (def raw-size (* w h ch))
  (printf "  gradient %dx%d: %d -> %d bytes (%.1f%%)" w h raw-size (length encoded)
          (* 100 (/ (length encoded) raw-size)))
  (print "  png gradient round-trip: OK"))

# 1x1 pixel
(let [encoded (png/encode {:width 1 :height 1 :channels 1 :data @"\x42"})
      decoded (png/decode encoded)]
  (assert (= (get (decoded :data) 0) 0x42) "1x1 pixel value")
  (print "  png 1x1 pixel: OK"))

# Verify PNG signature
(let [encoded (png/encode {:width 1 :height 1 :channels 1 :data @"\x00"})]
  (assert (= (get encoded 0) 0x89) "PNG signature byte 0")
  (assert (= (get encoded 1) 0x50) "PNG signature byte 1 = P")
  (assert (= (get encoded 2) 0x4E) "PNG signature byte 2 = N")
  (assert (= (get encoded 3) 0x47) "PNG signature byte 3 = G")
  (print "  png signature: OK"))

(print "--- all png tests passed ---")
