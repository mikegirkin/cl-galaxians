(in-package :galaxians-spec)

(def-suite tileset-spec)
(in-suite tileset-spec)

(defun origins (&rest args)
  (coerce (apply #'g::tileset-tile-origins args) 'list))

(test tileset-single-tile
  (is (equal '((0 0)) (origins 32 32))))

(test tileset-default-tile-size-is-32
  (is (equal '((0 0) (32 0) (0 32) (32 32))
             (origins 64 64))))

(test tileset-indexing-goes-row-by-row
  (is (equal '((0 0) (16 0) (32 0)
               (0 8) (16 8) (32 8))
             (origins 48 16 :tile-width 16 :tile-height 8))))

(test tileset-non-square-shape
  (is (= 12 (length (origins 128 96))))
  (is (equal '(96 64) (car (last (origins 128 96))))))

(test tileset-exclude-filters-by-index
  (is (equal '((32 0) (32 32))
             (origins 64 64 :exclude '(0 2)))))

(test tileset-exclude-all
  (is (null (origins 64 64 :exclude '(0 1 2 3)))))

(test tileset-not-divisible-fails
  (signals error (origins 100 64))
  (signals error (origins 64 100))
  (signals error (origins 64 64 :tile-width 48)))

(test tileset-invalid-tile-size-fails
  (signals error (origins 64 64 :tile-width 0))
  (signals error (origins 64 64 :tile-height -32)))

(test tileset-exclude-out-of-range-fails
  (signals error (origins 64 64 :exclude '(4)))
  (signals error (origins 64 64 :exclude '(-1))))

(test load-tileset-missing-file-fails
  (signals error (g::load-tileset "images/no-such-tileset.png")))
