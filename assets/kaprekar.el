;;; kaprekar.el --- Where does DEAD BEEF go?  -*- lexical-binding: t; -*-

;; Load this file, then M-x kaprekar-walk or M-x kaprekar-census.
;; Each word has exactly four digits.  Never discard a leading zero.

(require 'cl-lib)
(require 'subr-x)

(defconst kaprekar--digits "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ")

(defun kaprekar--gaps (digits)
  "Return the outer and inner gaps of four digit values."
  (pcase-let ((`(,a ,b ,c ,d) (sort (copy-sequence digits) #'>)))
    (cons (- a d) (- b c))))

(defun kaprekar--step (base gaps)
  "Express x(BASE³−1) + y(BASE²−BASE) as four digits."
  (let ((x (car gaps)) (y (cdr gaps)))
    (cond ((zerop x) '(0 0 0 0))
          ((zerop y) (list (1- x) (1- base) (1- base) (- base x)))
          (t (list x (1- y) (- base 1 y) (- base x))))))

(defun kaprekar--word (digits)
  (concat (mapcar (lambda (i) (aref kaprekar--digits i)) digits)))

(defun kaprekar--check-base (base)
  (unless (and (integerp base) (<= 2 base 36))
    (user-error "Choose an integer base from 2 through 36")))

(defun kaprekar-walk (word base)
  "Follow WORD through the first repeated word, returning a list of strings."
  (interactive (list (read-string "Four digits: " "DEAD") (read-number "Base: " 16)))
  (kaprekar--check-base base)
  (setq word (upcase word))
  (let ((digits (mapcar (lambda (ch) (cl-position ch kaprekar--digits)) word)) path)
    (unless (and (= 4 (length digits)) (cl-every (lambda (d) (and d (< d base))) digits))
      (user-error "Expected four base-%d digits" base))
    (while (not (member word path))
      (push word path)
      (setq digits (kaprekar--step base (kaprekar--gaps digits))
            word (kaprekar--word digits)))
    (let ((result (nreverse (cons word path))))
      (when (called-interactively-p 'interactive) (message "%s" (string-join result " → ")))
      result)))

(defun kaprekar--weight (base x y)
  ;; Up to translation, the sorted digits are x, t+y, t, 0 (0 ≤ t ≤ x−y).
  ;; If y=0: two triples and x−1 single pairs. If x=y: two pairs.
  ;; Otherwise: two single pairs at the endpoints, all distinct inside.
  (* (- base x) (cond ((zerop y) (+ 8 (* 12 (1- x))))
                       ((= x y) 6)
                       (t (* 24 (- x y))))))

(defun kaprekar-census (base)
  "Return (CYCLE . POPULATION) entries, excluding the BASE repdigits."
  (interactive (list (read-number "Base: " 16)))
  (kaprekar--check-base base)
  (let ((owner (make-hash-table :test 'equal)) basins)
    (cl-loop for x from 1 below base do
             (cl-loop for y from 0 to x do
                      (let ((p (cons x y)) path basin)
                        (while (not (or (setq basin (gethash p owner)) (member p path)))
                          (push p path)
                          (setq p (kaprekar--gaps (kaprekar--step base p))))
                        (unless basin
                          (let ((ring (member p (reverse path))))
                            (setq basin (cons (mapcar (lambda (g) (kaprekar--word (kaprekar--step base g))) ring) 0))
                            (push basin basins)))
                        (dolist (g path) (puthash g basin owner))
                        (cl-incf (cdr basin) (kaprekar--weight base x y)))))
    (setq basins (sort basins (lambda (a b) (< (length (car a)) (length (car b))))))
    (when (called-interactively-p 'interactive)
      (with-output-to-temp-buffer "*Kaprekar*"
        (princ (format "Base %d · four digits · %d nonconstant words\n\n" base (- (expt base 4) base)))
        (dolist (b basins)
          (princ (format "%8d    %s ↺\n" (cdr b) (string-join (car b) " → "))))))
    basins))

(provide 'kaprekar)
;;; kaprekar.el ends here
