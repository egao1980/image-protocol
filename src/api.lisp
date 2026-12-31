(in-package #:image-protocol)

(defun %read-source (source limits)
  "SOURCE (octets, pathname or binary stream) → octets, at most
MAX-INPUT-BYTES."
  (let ((max (image-limits-max-input-bytes limits)))
    (flet ((from-stream (in)
             ;; Read straight into a growing vector (buffer-protocol), not
             ;; VECTOR-PUSH-EXTEND per byte (#11).
             (handler-case (stack-buffer:read-stream-octets in :max max)
               (stack-buffer:buffer-limit-exceeded (e)
                 (error 'image-limit-exceeded :limit :input-bytes :allowed max
                                              :actual (stack-buffer:buffer-limit-exceeded-actual e)))))
           (from-file (in)
             ;; The size is known: check it first, then one READ-SEQUENCE.
             (let ((n (file-length in)))
               (%over :input-bytes max n nil)
               (let ((out (make-array n :element-type '(unsigned-byte 8))))
                 (let ((got (read-sequence out in)))
                   (if (= got n) out (subseq out 0 got)))))))
      (etypecase source
        ((simple-array (unsigned-byte 8) (*))
         (%over :input-bytes max (length source) nil)
         source)
        ((vector (unsigned-byte 8))
         (%over :input-bytes max (length source) nil)
         (coerce source 'octets))
        ((or pathname string)
         (with-open-file (in source :element-type '(unsigned-byte 8)) (from-file in)))
        (stream (from-stream source))))))

(defun %resolve-format (octets format)
  "→ the format to decode as: FORMAT if given (warning on a mismatch with the
data's signature), else the sniffed one, else IMAGE-UNKNOWN-FORMAT."
  (let ((detected (sniff-format octets)))
    (cond ((and format detected (not (eq format detected)))
           (warn 'image-format-mismatch :declared format :detected detected)
           format)
          (format format)
          (detected detected)
          (t (error 'image-unknown-format)))))

(defun %with-backends (format operation formats function)
  "Call FUNCTION on the best backend for FORMAT / OPERATION. Restarts:
TRY-NEXT-BACKEND after a decode/encode error, USE-VALUE with a backend."
  (when (and (eq operation :decode) (not (member format formats)))
    (error 'image-unsupported-format :format format :operation operation))
  (let ((candidates (%candidates format operation)))
    (loop
      (when (null candidates)
        (restart-case (error 'image-unsupported-format :format format :operation operation)
          (use-value (backend)
            :report "Use another backend."
            (return (funcall function backend)))))
      (let ((backend (pop candidates)))
        (restart-case (return (funcall function backend))
          (try-next-backend ()
            :report "Try the next backend that supports this format."
            :test (lambda (c) (declare (ignore c)) candidates)
            nil)
          (use-value (other)
            :report "Use another backend."
            (return (funcall function other))))))))

(defun probe-image (source &key format (formats *enabled-formats*) (limits *image-limits*))
  "→ IMAGE-INFO for SOURCE without decoding pixels."
  (let* ((octets (%read-source source limits))
         (format (%resolve-format octets format)))
    (%with-backends format :decode formats
                    (lambda (backend)
                      (let ((info (backend-probe backend format octets)))
                        (unless (image-info-orientation info)
                          (setf (image-info-orientation info) (%orientation-for format octets)))
                        info)))))

(defun %orientation-for (format octets)
  (when (eq format :jpeg) (exif-orientation octets)))

(defun %precheck (format octets limits &key (frames 1))
  "Refuse oversized images from the header alone, before any backend runs."
  (multiple-value-bind (w h) (peek-dimensions format octets)
    (when w (check-dimensions w h 1 :limits limits :format format :frames frames))))

(defun %finish (image format octets orient)
  (%check-image image)
  (unless (image-orientation image)
    (setf (image-orientation image) (%orientation-for format octets)))
  (if orient (apply-orientation image) image))

(defun decode-image (source &key format (formats *enabled-formats*) (limits *image-limits*)
                                 orient backend)
  "Decode the first frame of SOURCE (octets, pathname or stream) → IMAGE; of
an icon file (:ICO, :ICNS) the largest image. FORMAT overrides sniffing.
FORMATS is the allow-list. ORIENT T applies EXIF orientation. BACKEND forces
a backend."
  (let* ((octets (%read-source source limits))
         (format (%resolve-format octets format))
         (*image-limits* limits))
    (%precheck format octets limits)
    (flet ((run (b) (%finish (backend-decode b format octets :limits limits) format octets orient)))
      (if backend (run backend) (%with-backends format :decode formats #'run)))))

(defun decode-frames (source &key format (formats *enabled-formats*) (limits *image-limits*) backend)
  "Decode every frame of SOURCE → IMAGE-SEQUENCE of composited IMAGE-FRAMEs;
of an icon file (:ICO, :ICNS) every image, each of its own size, in file order."
  (let* ((octets (%read-source source limits))
         (format (%resolve-format octets format))
         (*image-limits* limits))
    (%precheck format octets limits)
    (flet ((run (b)
             (let ((seq (backend-decode b format octets :limits limits :frames t)))
               (check-frames (length (image-sequence-frames seq)) :limits limits :format format)
               (mapc #'%check-image (image-sequence-frames seq))
               seq)))
      (if backend (run backend) (%with-backends format :decode formats #'run)))))

(defun map-frames (function source &rest keys &key &allow-other-keys)
  "Call FUNCTION on each frame of SOURCE in order. → the sequence's loop count."
  (let ((seq (apply #'decode-frames source keys)))
    (mapc function (image-sequence-frames seq))
    (image-sequence-loop-count seq)))

(defparameter +encode-defaults+
  ;; Subsampling has no default: a backend picks its own unless asked (at the
  ;; default quality 90, stb uses 4:2:0), so only explicit requests are checked.
  '((:jpeg :quality 90)
    (:png :compression-level 6)))

(defparameter +encode-options+
  '(:quality :compression-level :subsampling :progressive :loop-count :backend-options :retina))

(defun %check-options (format options)
  (loop for key in options by #'cddr
        unless (and (member key +encode-options+)
                    (or (not (eq key :retina)) (eq format :icns)))
          do (error 'image-unsupported-option :format format :option key))
  (destructuring-bind (&key quality compression-level subsampling progressive loop-count
                         backend-options retina) options
    (declare (ignore progressive backend-options retina))
    (when quality (check-type quality (integer 1 100)))
    (when compression-level (check-type compression-level (integer 0 9)))
    (when subsampling (check-type subsampling (member :444 :422 :420)))
    (when loop-count (check-type loop-count (integer 0))))
  (append options (rest (assoc format +encode-defaults+))))

(defun %icon-sequence (images format)
  "IMAGES (an image, a list of images or an IMAGE-SEQUENCE) → an
IMAGE-SEQUENCE for an icon file: at least one image, all of different sizes,
smallest first, so the same images give the same file in any order."
  (let ((images (typecase images
                  (image (list images))
                  (image-sequence (image-sequence-frames images))
                  (t images))))
    (flet ((fail (control &rest args)
             (error 'image-encode-error :format format :cause (apply #'format nil control args)))
           (size (image) (list (image-width image) (image-height image))))
      (unless (and (consp images) (every #'image-p images))
        (fail "an image, or several images of different sizes, expected"))
      (mapc #'%check-image images)
      (loop for (image . rest) on images
            when (find (size image) rest :key #'size :test #'equal)
              do (fail "two images of ~{~D × ~D~}" (size image)))
      (make-image-sequence
       :frames (sort (copy-list images)
                     (lambda (a b)
                       (destructuring-bind ((aw ah) (bw bh)) (list (size a) (size b))
                         (or (< aw bw) (and (= aw bw) (< ah bh))))))))))

(defun encode-image (image format &rest options &key backend &allow-other-keys)
  "Encode IMAGE as FORMAT → octets. Options: :QUALITY 1–100, :COMPRESSION-LEVEL
0–9, :SUBSAMPLING (:444 :422 :420), :PROGRESSIVE, :LOOP-COUNT, :RETINA,
:BACKEND-OPTIONS. Defaults: JPEG quality 90, PNG level 6.
No metadata is written.

The icon formats :ICO and :ICNS hold one picture in several sizes: there
IMAGE may also be a list of images or an IMAGE-SEQUENCE, in any order, each
of a different size (ICON-IMAGES makes them from one large image). :RETINA T
(:ICNS only) also stores each image as the 2x version of the size half as
large, where the format has one."
  (let ((image (cond ((member format +icon-formats+) (%icon-sequence image format))
                     ((or (listp image) (image-sequence-p image))
                      (error 'image-unsupported-feature :format format
                                                        :feature "several images in one file"))
                     (t (%check-image image))))
        (options (copy-list options)))
    (remf options :backend)
    (let ((options (%check-options format options)))
      (flet ((run (b) (apply #'backend-encode b image format options)))
        (if backend (run backend) (%with-backends format :encode nil #'run))))))
