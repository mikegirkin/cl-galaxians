(in-package :galaxians)

(defun tileset-tile-origins (tileset-width tileset-height
                             &key (tile-width 32) (tile-height 32) (exclude '()))
  "Return a vector of (X Y) pixel origins (top-left corners, bitmap coordinates)
of the tiles in a TILESET-WIDTH x TILESET-HEIGHT tileset made of
TILE-WIDTH x TILE-HEIGHT tiles.

Tiles are indexed from 0 at the top-left corner, going right within a row and
then row by row downwards. Tiles whose indices are listed in EXCLUDE are
omitted from the result; the remaining tiles keep their relative order.

Signals an error if the tileset can't be divided into whole tiles, or if any
index in EXCLUDE does not refer to an existing tile."
  (unless (and (integerp tile-width) (plusp tile-width)
               (integerp tile-height) (plusp tile-height))
    (error "Tile size must be positive integers, got ~ax~a" tile-width tile-height))
  (unless (and (zerop (mod tileset-width tile-width))
               (zerop (mod tileset-height tile-height)))
    (error "Tileset of size ~ax~a can't be divided into whole tiles of size ~ax~a"
           tileset-width tileset-height tile-width tile-height))
  (let* ((columns (floor tileset-width tile-width))
         (rows (floor tileset-height tile-height))
         (tile-count (* columns rows)))
    (dolist (index exclude)
      (unless (and (integerp index) (< -1 index tile-count))
        (error "Excluded tile index ~a is out of range [0, ~a)" index tile-count)))
    (coerce (loop :for index :from 0 :below tile-count
                  :unless (member index exclude)
                    :collect (multiple-value-bind (row column) (floor index columns)
                               (list (* column tile-width) (* row tile-height))))
            'vector)))

(defun load-tileset (path &key (tile-width 32) (tile-height 32) (exclude '()))
  "Load the tileset image at PATH (relative to the resources folder) and return
a vector of sub-bitmaps, one per tile, ordered and filtered as described in
`tileset-tile-origins'. The whole tileset bitmap is returned as the second value.

The sub-bitmaps share memory with the tileset bitmap, so it must outlive them.

Signals an error if the file is missing or can't be loaded, if the tileset
can't be divided into whole tiles, or if EXCLUDE refers to a non-existent tile."
  (unless (probe-file (asset path))
    (error "Tileset file ~a does not exist" (asset path)))
  (let* ((tileset (load-bitmap path))
         (origins (handler-bind ((error (lambda (c)
                                          (declare (ignore c))
                                          (al:destroy-bitmap tileset))))
                    (tileset-tile-origins (al:get-bitmap-width tileset)
                                          (al:get-bitmap-height tileset)
                                          :tile-width tile-width
                                          :tile-height tile-height
                                          :exclude exclude))))
    (values (map 'vector
                 (lambda (origin)
                   (destructuring-bind (x y) origin
                     (al:create-sub-bitmap tileset x y tile-width tile-height)))
                 origins)
            tileset)))
