<p align="center"><b>МОНУ НТУУ КПІ ім. Ігоря Сікорського ФПМ СПіСКС</b></p>
<p align="center">
<b>Звіт з лабораторної роботи 3</b><br/>
"Конструктивний і деструктивний підходи до роботи зі списками"<br/>
дисципліни "Вступ до функціонального програмування"
</p>
<p align="right"><b>Студент</b>: Коваленко Едуард Дмитрович КВ-13</p>
<p align="right"><b>Рік</b>: 2025</p>

## Загальне завдання
Реалізувати алгоритм сортування чисел у списку двома способами:
1. **Функціональний варіант** - з використанням рекурсії та конструктивного підходу (створення нових списків без модифікації вхідних даних)
2. **Імперативний варіант** - з використанням циклів та деструктивних операцій (модифікація копії списку)

## Варіант 3
**Алгоритм сортування обміном №2** (із використанням прапорця) за незменшенням.

Алгоритм є модифікацією бульбашкового сортування з оптимізацією через прапорець, який дозволяє завершити сортування раніше, якщо список вже відсортований.

## Лістинг функції з використанням конструктивного підходу
```lisp
;;; Functional implementation using recursion and constructive approach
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
```

### Тестові набори та утиліти
```lisp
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

(defun test-functional-sort ()
  "Test suite for functional implementation."
  (format t "~%========== FUNCTIONAL IMPLEMENTATION TESTS ==========~%")
  (let ((test-cases 
         (list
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
    (let ((passed 0))
      (dolist (test test-cases)
        (when (test-sorting-function 
               (first test)
               #'bubble-sort-functional
               (second test)
               (third test))
          (setf passed (+ passed 1))))
      (format t "~%Result: ~A/~A tests passed~%"
              passed (length test-cases)))))
```

### Тестування
```lisp
CL-USER> (test-functional-sort)

========== FUNCTIONAL IMPLEMENTATION TESTS ==========

Test: Empty list
  Input:    NIL
  Expected: NIL
  Result:   NIL
  Status:   PASSED

Test: Single element
  Input:    (5)
  Expected: (5)
  Result:   (5)
  Status:   PASSED

Test: Two elements (sorted)
  Input:    (1 2)
  Expected: (1 2)
  Result:   (1 2)
  Status:   PASSED

Test: Two elements (unsorted)
  Input:    (2 1)
  Expected: (1 2)
  Result:   (1 2)
  Status:   PASSED

Test: Already sorted
  Input:    (1 2 3 4 5)
  Expected: (1 2 3 4 5)
  Result:   (1 2 3 4 5)
  Status:   PASSED

Test: Reverse sorted
  Input:    (5 4 3 2 1)
  Expected: (1 2 3 4 5)
  Result:   (1 2 3 4 5)
  Status:   PASSED

Test: Random order
  Input:    (3 1 4 1 5 9 2 6)
  Expected: (1 1 2 3 4 5 6 9)
  Result:   (1 1 2 3 4 5 6 9)
  Status:   PASSED

Test: Duplicates
  Input:    (5 2 8 2 1 5)
  Expected: (1 2 2 5 5 8)
  Result:   (1 2 2 5 5 8)
  Status:   PASSED

Test: Negative numbers
  Input:    (-3 5 -1 0 2 -5)
  Expected: (-5 -3 -1 0 2 5)
  Result:   (-5 -3 -1 0 2 5)
  Status:   PASSED

Test: Large numbers
  Input:    (100 -50 75 0 25)
  Expected: (-50 0 25 75 100)
  Result:   (-50 0 25 75 100)
  Status:   PASSED

Result: 10/10 tests passed
```

## Лістинг функції з використанням деструктивного підходу
```lisp
;;; Imperative implementation using loops and destructive operations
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

;;; Alternative implementation using DO loop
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
```

### Тестові набори та утиліти
```lisp
(defun test-imperative-sort ()
  "Test suite for imperative implementation."
  (format t "~%========== IMPERATIVE IMPLEMENTATION TESTS ==========~%")
  (let ((test-cases 
         (list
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
    (let ((passed 0))
      (dolist (test test-cases)
        (when (test-sorting-function 
               (first test)
               #'bubble-sort-imperative
               (second test)
               (third test))
          (setf passed (+ passed 1))))
      (format t "~%Result: ~A/~A tests passed~%"
              passed (length test-cases)))))

(defun demonstrate-preservation ()
  "Demonstrates that original list is preserved in both implementations."
  (format t "~%========== ORIGINAL LIST PRESERVATION TEST ==========~%")
  (let ((test-list '(64 34 25 12 22 11 90)))
    (format t "Original list: ~A~%" test-list)
    (format t "After functional sort: ~A~%" (bubble-sort-functional test-list))
    (format t "Original unchanged: ~A~%" test-list)
    (format t "After imperative sort: ~A~%" (bubble-sort-imperative test-list))
    (format t "Original still unchanged: ~A~%" test-list)))
```

### Тестування
```lisp
CL-USER> (test-imperative-sort)

========== IMPERATIVE IMPLEMENTATION TESTS ==========

Test: Empty list
  Input:    NIL
  Expected: NIL
  Result:   NIL
  Status:   PASSED

Test: Single element
  Input:    (5)
  Expected: (5)
  Result:   (5)
  Status:   PASSED

Test: Two elements (sorted)
  Input:    (1 2)
  Expected: (1 2)
  Result:   (1 2)
  Status:   PASSED

Test: Two elements (unsorted)
  Input:    (2 1)
  Expected: (1 2)
  Result:   (1 2)
  Status:   PASSED

Test: Already sorted
  Input:    (1 2 3 4 5)
  Expected: (1 2 3 4 5)
  Result:   (1 2 3 4 5)
  Status:   PASSED

Test: Reverse sorted
  Input:    (5 4 3 2 1)
  Expected: (1 2 3 4 5)
  Result:   (1 2 3 4 5)
  Status:   PASSED

Test: Random order
  Input:    (3 1 4 1 5 9 2 6)
  Expected: (1 1 2 3 4 5 6 9)
  Result:   (1 1 2 3 4 5 6 9)
  Status:   PASSED

Test: Duplicates
  Input:    (5 2 8 2 1 5)
  Expected: (1 2 2 5 5 8)
  Result:   (1 2 2 5 5 8)
  Status:   PASSED

Test: Negative numbers
  Input:    (-3 5 -1 0 2 -5)
  Expected: (-5 -3 -1 0 2 5)
  Result:   (-5 -3 -1 0 2 5)
  Status:   PASSED

Test: Large numbers
  Input:    (100 -50 75 0 25)
  Expected: (-50 0 25 75 100)
  Result:   (-50 0 25 75 100)
  Status:   PASSED

Result: 10/10 tests passed

CL-USER> (demonstrate-preservation)

========== ORIGINAL LIST PRESERVATION TEST ==========
Original list: (64 34 25 12 22 11 90)
After functional sort: (11 12 22 25 34 64 90)
Original unchanged: (64 34 25 12 22 11 90)
After imperative sort: (11 12 22 25 34 64 90)
Original still unchanged: (64 34 25 12 22 11 90)
```

## Висновки
В ході виконання лабораторної роботи було успішно реалізовано алгоритм сортування обміном з прапорцем двома різними підходами:

1. **Функціональний підхід** - використовує рекурсію та створює нові списки на кожному проході, зберігаючи незмінність даних. Прапорець реалізований через повернення пари значень.

2. **Імперативний підхід** - використовує цикли та деструктивно модифікує копію списку за допомогою `rotatef`. Прапорець реалізований як змінна стану.

Обидві реалізації успішно пройшли всі тести та зберігають оригінальний список незмінним. Використання прапорця дозволяє оптимізувати алгоритм для частково відсортованих списків, зменшуючи складність з O(n²) до O(n) у найкращому випадку.