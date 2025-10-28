
;;; Variant 3: Exchange Sort #2 (with flag) in ascending order

;;; FUNCTIONAL IMPLEMENTATION (Recursive + Constructive)

(defun bubble-sort-functional (lst)
  "Sorts list of numbers in ascending order using bubble sort with flag.
   Functional implementation using recursion and constructive approach."
  (if (null lst)
      nil
      (bubble-sort-recursive lst)))

(defun bubble-sort-recursive (lst)
  "Main recursive sorting function with flag optimization."
  (let ((pass-result (bubble-pass lst nil nil)))
    (if (car pass-result)  ; if swapped occurred
        (bubble-sort-recursive (cdr pass-result))  ; continue sorting
        (cdr pass-result))))  ; no swaps - list is sorted

(defun bubble-pass (lst acc swapped)
  "Makes one pass through the list, bubbling largest element.
   Returns (swapped-flag . resulting-list)."
  (cond
    ((null lst) (cons swapped (reverse-list acc)))
    ((null (cdr lst)) (cons swapped (reverse-list (cons (car lst) acc))))
    ((> (car lst) (cadr lst))  ; need to swap
     (bubble-pass (cons (car lst) (cddr lst))  ; skip second, will add it first
                  (cons (cadr lst) acc)  ; add second element (smaller)
                  t))  ; set swapped flag
    (t  ; no swap needed
     (bubble-pass (cdr lst) 
                  (cons (car lst) acc)
                  swapped))))

(defun reverse-list (lst)
  "Reverses a list using tail recursion."
  (reverse-helper lst nil))

(defun reverse-helper (lst acc)
  "Helper function for reversing list."
  (cond
    ((null lst) acc)
    (t (reverse-helper (cdr lst) (cons (car lst) acc)))))

;;; Alternative functional implementation (cleaner version)
(defun bubble-sort-functional-v2 (lst)
  "Alternative functional bubble sort implementation."
  (if (null lst)
      nil
      (let ((sorted (bubble-iteration lst)))
        (if (equal lst sorted)  ; no changes - sorted
            sorted
            (bubble-sort-functional-v2 sorted)))))

(defun bubble-iteration (lst)
  "Single iteration of bubble sort - moves largest to end."
  (cond
    ((null lst) nil)
    ((null (cdr lst)) lst)
    ((> (car lst) (cadr lst))
     (cons (cadr lst) 
           (bubble-iteration (cons (car lst) (cddr lst)))))
    (t (cons (car lst) 
             (bubble-iteration (cdr lst))))))


;;; IMPERATIVE IMPLEMENTATION (Loops + Destructive)


(defun bubble-sort-imperative (lst)
  "Sorts list of numbers in ascending order using bubble sort with flag.
   Imperative implementation using loops and destructive operations."
  (if (null lst)
      nil
      (let ((result (copy-list lst)))  ; create copy to avoid modifying original
        (bubble-sort-destructive result))))

(defun bubble-sort-destructive (lst)
  "Destructively sorts list using bubble sort with flag."
  (let ((swapped t))  ; flag to track if any swaps occurred
    (loop while swapped do
          (setf swapped nil)  ; reset flag for this pass
          (let ((current lst))
            (loop while (cdr current) do
                  (when (> (car current) (cadr current))
                    ;; Swap elements destructively
                    (rotatef (car current) (cadr current))
                    (setf swapped t))  ; set flag - swap occurred
                  (setf current (cdr current))))))
  lst)

;;; Alternative imperative implementation with DO loop
(defun bubble-sort-imperative-v2 (lst)
  "Alternative imperative implementation using DO loop."
  (if (null lst)
      nil
      (let ((result (copy-list lst)))
        (do ((swapped t))  ; initialize flag
            ((not swapped) result)  ; exit when no swaps
          (setf swapped nil)  ; reset for this pass
          (do ((current result (cdr current)))
              ((null (cdr current)))  ; until end of list
            (when (> (car current) (cadr current))
              ;; Swap using temporary variable
              (let ((temp (car current)))
                (setf (car current) (cadr current))
                (setf (cadr current) temp)
                (setf swapped t))))))))


;;; TESTING FUNCTIONS


(defun test-sorting-function (name func input expected)
  "Tests a sorting function with given input and expected output."
  (let ((result (funcall func input)))
    (let ((passed (equal result expected)))
      (format t "~%Test: ~A~%" name)
      (format t "  Input:    ~A~%" input)
      (format t "  Expected: ~A~%" expected)
      (format t "  Result:   ~A~%" result)
      (format t "  Status:   ~A~%" (if passed "PASSED" "FAILED"))
      passed)))

(defun run-all-tests ()
  "Runs comprehensive tests for both implementations."
  (format t "~%====================================================")
  (format t "~%       BUBBLE SORT WITH FLAG - TEST SUITE")
  (format t "~%====================================================")
  
  (let ((test-cases 
         (list
          ;; Test name, input, expected output
          (list "Empty list" nil nil)
          (list "Single element" '(5) '(5))
          (list "Two elements (sorted)" '(1 2) '(1 2))
          (list "Two elements (unsorted)" '(2 1) '(1 2))
          (list "Already sorted" '(1 2 3 4 5) '(1 2 3 4 5))
          (list "Reverse sorted" '(5 4 3 2 1) '(1 2 3 4 5))
          (list "Random order" '(3 1 4 1 5 9 2 6) '(1 1 2 3 4 5 6 9))
          (list "Duplicates" '(5 2 8 2 1 5) '(1 2 2 5 5 8))
          (list "Negative numbers" '(-3 5 -1 0 2 -5) '(-5 -3 -1 0 2 5))
          (list "Large numbers" '(100 -50 75 0 25) '(-50 0 25 75 100)))))
    
    ;; Test functional implementation
    (format t "~%========== FUNCTIONAL IMPLEMENTATION ==========~%")
    (let ((func-passed 0))
      (dolist (test test-cases)
        (when (test-sorting-function 
               (first test)
               #'bubble-sort-functional
               (second test)
               (third test))
          (setf func-passed (+ func-passed 1))))
      (format t "~%Functional Implementation: ~A/~A tests passed~%"
              func-passed (length test-cases)))
    
    ;; Test functional v2
    (format t "~%========== FUNCTIONAL V2 IMPLEMENTATION ==========~%")
    (let ((func2-passed 0))
      (dolist (test test-cases)
        (when (test-sorting-function 
               (first test)
               #'bubble-sort-functional-v2
               (second test)
               (third test))
          (setf func2-passed (+ func2-passed 1))))
      (format t "~%Functional V2 Implementation: ~A/~A tests passed~%"
              func2-passed (length test-cases)))
    
    ;; Test imperative implementation
    (format t "~%========== IMPERATIVE IMPLEMENTATION ==========~%")
    (let ((imp-passed 0))
      (dolist (test test-cases)
        (when (test-sorting-function 
               (first test)
               #'bubble-sort-imperative
               (second test)
               (third test))
          (setf imp-passed (+ imp-passed 1))))
      (format t "~%Imperative Implementation: ~A/~A tests passed~%"
              imp-passed (length test-cases)))
    
    ;; Test imperative v2
    (format t "~%========== IMPERATIVE V2 IMPLEMENTATION ==========~%")
    (let ((imp2-passed 0))
      (dolist (test test-cases)
        (when (test-sorting-function 
               (first test)
               #'bubble-sort-imperative-v2
               (second test)
               (third test))
          (setf imp2-passed (+ imp2-passed 1))))
      (format t "~%Imperative V2 Implementation: ~A/~A tests passed~%"
              imp2-passed (length test-cases)))))


;;; DEMONSTRATION


(defun demonstrate ()
  "Demonstrates both sorting implementations."
  (format t "~%====================================================")
  (format t "~%         BUBBLE SORT DEMONSTRATION")
  (format t "~%====================================================")
  
  (let ((test-list '(64 34 25 12 22 11 90)))
    (format t "~%Original list: ~A~%" test-list)
    (format t "~%Functional sort: ~A~%" (bubble-sort-functional test-list))
    (format t "~%Functional v2:   ~A~%" (bubble-sort-functional-v2 test-list))
    (format t "~%Imperative sort: ~A~%" (bubble-sort-imperative test-list))
    (format t "~%Imperative v2:   ~A~%" (bubble-sort-imperative-v2 test-list))
    (format t "~%Original unchanged: ~A~%" test-list)))

;;; Run tests and demonstration
(demonstrate)
(run-all-tests)