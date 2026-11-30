(defun factorielle (n)
  (if (<= n 1)
      1
      (* n (factorielle (- n 1)))))

(printfn (factorielle 5))
