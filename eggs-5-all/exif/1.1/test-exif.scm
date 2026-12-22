(cond-expand
 (chicken-4
  (use exif srfi-4))
 (chicken-5
  (import exif srfi-4))
 (else
  (error "Unsupported CHICKEN version.")))

(print (tag-alist-from-file "img_3942.jpg" '(model make date-time)))
(and-let* ((thumb (thumbnail->u8vector "sony-cybershot.jpg")))
  (with-output-to-file "thumb.jpg" (lambda ()
                                     (display (blob->string (u8vector->blob thumb))))))
