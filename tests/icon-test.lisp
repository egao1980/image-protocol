(in-package #:image-protocol/tests)

;;; Icon files (#19): one file, several sizes. The codecs live in backends;
;;; here a mock records what the protocol hands to one.

(defclass icon-mock (img:image-backend)
  ((image :initform nil :accessor icon-mock-image)
   (options :initform nil :accessor icon-mock-options)))

(defmethod img:backend-formats ((b icon-mock))
  '((:ico :encode 50) (:icns :encode 50) (:png :encode 50)))

(defmethod img:backend-encode ((b icon-mock) image format &rest options &key &allow-other-keys)
  (declare (ignore format))
  (setf (icon-mock-image b) image
        (icon-mock-options b) options)
  (octets '(1 2 3)))

(defun square (size &optional (format :rgba))
  (img:make-image :width size :height size :format format
                  :pixels (make-array (* size size (img:channels format))
                                      :element-type '(unsigned-byte 8) :initial-element 200)))

(defun sizes (images)
  (mapcar (lambda (i) (list (img:image-width i) (img:image-height i))) images))

(defun sizes-given (mock)
  (sizes (img:image-sequence-frames (icon-mock-image mock))))

(deftest icon-encoding-takes-several-images
  (let ((mock (make-instance 'icon-mock)))
    (with-backends (mock)
      (testing "a list arrives as a sequence, smallest first"
        (ok (equalp (octets '(1 2 3)) (img:encode-image (list (square 48) (square 16) (square 32)) :ico)))
        (ok (typep (icon-mock-image mock) 'img:image-sequence))
        (ok (equal '((16 16) (32 32) (48 48)) (sizes-given mock))))
      (testing "so does an image-sequence"
        (img:encode-image (img:make-image-sequence :frames (list (square 32) (square 16))) :icns)
        (ok (equal '((16 16) (32 32)) (sizes-given mock))))
      (testing "and one image"
        (img:encode-image (square 16) :ico)
        (ok (equal '((16 16)) (sizes-given mock))))
      (testing "other formats still get the image itself"
        (let ((image (square 4)))
          (img:encode-image image :png)
          (ok (eq image (icon-mock-image mock))))))))

(deftest icon-encoding-refusals
  (with-backends ((make-instance 'icon-mock))
    (ok (signals (img:encode-image '() :ico) 'img:image-encode-error))
    (ok (signals (img:encode-image (list (square 16) (square 16)) :ico) 'img:image-encode-error))
    (ok (signals (img:encode-image (list (square 16) 42) :ico) 'img:image-encode-error))
    (ok (signals (img:encode-image (list (square 16) (square 32)) :png)
                 'img:image-unsupported-feature))
    (let ((bad (square 16)))
      (setf (img:image-pixels bad) (octets '(1 2)))
      (ok (signals (img:encode-image (list (square 32) bad) :ico) 'img:image-corrupt)))))

(deftest retina-option
  (let ((mock (make-instance 'icon-mock)))
    (with-backends (mock)
      (img:encode-image (square 32) :icns :retina t)
      (ok (eq t (getf (icon-mock-options mock) :retina)))
      (ok (signals (img:encode-image (square 32) :ico :retina t) 'img:image-unsupported-option))
      (ok (signals (img:encode-image (square 32) :png :retina t) 'img:image-unsupported-option)))))

(deftest-parametrize icon-images-sizes
    ((source format sizes expected)
     (1024 :ico nil '(16 24 32 48 64 256))
     (1024 :icns nil '(16 32 64 128 256 512 1024))
     (100 :ico nil '(16 24 32 48 64))        ; never enlarged
     (300 :icns nil '(16 32 64 128 256))
     (64 :ico '(64 16) '(64 16)))
  (let ((image (square source)))
    (ok (equal (mapcar (lambda (s) (list s s)) expected)
               (sizes (if sizes
                          (img:icon-images image format :sizes sizes)
                          (img:icon-images image format)))))))

(deftest icon-images-resizes
  (let ((image (square 64)))
    (ok (equalp (img:resize-image image 16 16 :filter :box)
                (first (img:icon-images image :ico :sizes '(16) :filter :box))))
    (ok (signals (img:icon-images image :ico :sizes '(16 128)) 'img:image-invalid-argument))
    (ok (signals (img:icon-images image :ico :sizes '(0)) 'img:image-invalid-argument))
    (ok (signals (img:icon-images image :png) 'img:image-invalid-argument))
    (ok (signals (img:icon-images (square 8) :ico) 'img:image-invalid-argument))
    (ok (signals (img:icon-images (img:crop-image image 0 0 64 32) :ico)
                 'img:image-invalid-argument))))

(deftest icon-signatures
  (ok (eq :ico (img:sniff-format (octets '(0 0 1 0 1 0)))))
  (ok (eq :icns (img:sniff-format (octets '(105 99 110 115 0 0 0 8)))))
  (testing "off by default, like every format beyond the usual four"
    (ok (signals (img:decode-image (octets '(105 99 110 115 0 0 0 8)))
                 'img:image-unsupported-format))))
