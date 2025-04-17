;;; sudoku.lisp --- Sudoku solver

;; Copyright (C) 2024 Ralph Schleicher

;; Redistribution and use in source and binary forms, with or without
;; modification, are permitted provided that the following conditions
;; are met:
;;
;;    * Redistributions of source code must retain the above copyright
;;      notice, this list of conditions and the following disclaimer.
;;
;;    * Redistributions in binary form must reproduce the above copyright
;;      notice, this list of conditions and the following disclaimer in
;;      the documentation and/or other materials provided with the
;;      distribution.
;;
;;    * Neither the name of the copyright holder nor the names of its
;;      contributors may be used to endorse or promote products derived
;;      from this software without specific prior written permission.
;;
;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
;; "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
;; LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
;; FOR A PARTICULAR PURPOSE ARE DISCLAIMED.  IN NO EVENT SHALL THE
;; COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
;; INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
;; BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
;; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
;; CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
;; LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
;; ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
;; POSSIBILITY OF SUCH DAMAGE.

;;; Code:

(defpackage #:de.ralph-schleicher.dlx-sudoku
  (:nicknames :rs-dlx-sudoku)
  (:use :common-lisp
        :iterate)
  (:export #:solve*
           #:solve)
  (:documentation
   "A Sudoku solver based on RS-DLX."))

(in-package :rs-dlx-sudoku)

(defvar *board* nil
  "The current Sudoku board.")

(defun make-board ()
  "Create a new Sudoku board."
  (make-array '(9 9) :displaced-to (make-array 81 :initial-element ())))

(defun make-marks ()
  "Create a fresh list of pencil marks."
  (list 1 2 3 4 5 6 7 8 9))

(defun not-given-p (value)
  "Return true if cell value VALUE is not given."
  (listp value))

(defun givenp (value)
  "Return true if cell value VALUE is given."
  (integerp value))

(defun eliminate (mark row-index column-index)
  "Remove pencil mark MARK from all cells in ROW-INDEX and COLUMN-INDEX."
  (iter (for column :from 0 :below 9)
        (for value = (aref *board* row-index column))
        (when (not-given-p value)
          (setf (aref *board* row-index column) (delete mark value))))
  (iter (for row :from 0 :below 9)
        (for value = (aref *board* row column-index))
        (when (not-given-p value)
          (setf (aref *board* row column-index) (delete mark value))))
  ;; Likewise for the cell's block.
  (let ((start-row (* (truncate row-index 3) 3))
        (start-column (* (truncate column-index 3) 3)))
    (iter (for row :from start-row :below (+ start-row 3))
          (iter (for column :from start-column :below (+ start-column 3))
                (for value = (aref *board* row column))
                (when (not-given-p value)
                  (setf (aref *board* row column) (delete mark value))))))
  ())

(defvar name-package (find-package :rs-dlx-sudoku)
  "The home package for row and column names.")

(defun encode-name (row column number &optional raw)
  "Encode the name of a possibility.

If optional argument RAW is true, arguments ROW and COLUMN are already
 one-based row and column indices.

Value is a symbol in the ‘name-package’ package."
  (when (not raw)
    (incf row)
    (incf column))
  (intern (format nil "R~AC~AN~A" row column number) name-package))

(defun decode-name (name &optional raw)
  "Decode the name of a possibility.

First argument NAME is a row name as returned by the ‘encode-name’
 function.
If optional second argument RAW is true, return the row index and
 column index as one-based indices.

Return the row index, column index, and number as multiple values."
  (let ((name (symbol-name name)))
    (let ((row    (digit-char-p (aref name 1)))
          (column (digit-char-p (aref name 3)))
          (number (digit-char-p (aref name 5))))
      (when (not raw)
        (decf row)
        (decf column))
      (values row column number))))

(defun make-sudoku-matrix ()
  "Return the full incidence matrix for Sudoku."
  (let ((a (rs-dlx:make-matrix (* 9 9 9) (* 9 9 4))) ;729×324
        (e (make-array '(9 9)
                       :element-type 'bit
                       :initial-contents '((1 0 0 0 0 0 0 0 0)
                                           (0 1 0 0 0 0 0 0 0)
                                           (0 0 1 0 0 0 0 0 0)
                                           (0 0 0 1 0 0 0 0 0)
                                           (0 0 0 0 1 0 0 0 0)
                                           (0 0 0 0 0 1 0 0 0)
                                           (0 0 0 0 0 0 1 0 0)
                                           (0 0 0 0 0 0 0 1 0)
                                           (0 0 0 0 0 0 0 0 1))))
        (i 0)
        (j 0))
    ;; Possibilities.
    (setf (rs-dlx:row-names a) (let (result)
                                 (iter (for row :from 1 :to 9)
                                       (iter (for column :from 1 :to 9)
                                             (iter (for number :from 1 :to 9)
                                                   (push (encode-name row column number t) result))))
                                 (nreverse result)))
    ;; Cell constraints.  All possible numbers for a cell.
    ;;
    ;; R1C1 = {R1C1N1, R1C1N2, R1C1N3, R1C1N4, R1C1N5, R1C1N6, R1C1N7, R1C1N8, R1C1N9}
    (setf i 0)
    (iter (repeat 81)
          (iter (repeat 9)
                (setf (rs-dlx:matrix-element a i j) 1)
                (incf i))
          (incf j))
    ;; Row constraints.  All possibilities for a number in a row.
    ;;
    ;; R1N1 = {R1C1N1, R1C2N1, R1C3N1, R1C4N1, R1C5N1, R1C6N1, R1C7N1, R1C8N1, R1C9N1}
    (setf i 0)
    (iter (repeat 9)
          (iter (repeat 9)
                (setf (rs-dlx:matrix-elements a i j) e)
                (incf i 9))
          (incf j 9))
    ;; Column constraints.  All possibilities for a number in a column.
    ;;
    ;; C1N1 = {R1C1N1, R2C1N1, R3C1N1, R4C1N1, R5C1N1, R6C1N1, R7C1N1, R8C1N1, R9C1N1}
    (setf i 0)
    (iter (repeat 9)
          (iter (repeat 9)
                (setf (rs-dlx:matrix-elements a i j) e)
                (incf i 9)
                (incf j 9))
          (decf j 81))
    (incf j 81)
    ;; Block constraints.  All possibilities for a number in a 3×3 block.
    ;; Blocks are numbered sequentially in row-major order.
    ;;
    ;; B1N1 = {R1C1N1, R1C2N1, R1C3N1, R2C1N1, R2C2N1, R2C3N1, R3C1N1, R3C2N1, R3C3N1}
    (setf i 0)
    (iter (repeat 3)
          (iter (repeat 3)
                (iter (repeat 3)
                      (iter (repeat 3)
                            (setf (rs-dlx:matrix-elements a i j) e)
                            (incf i 9))
                      (incf j 9))
                (decf j 27))
          (incf j 27))
    ;; Return value.
    a))

(defvar sudoku-matrix-elements
  (let ((a (make-sudoku-matrix)))
    (iter (for i :from 0 :below (rs-dlx:matrix-rows a))
          ;; See call of ‘rs-dlx:add-matrix-row’ below.
          (collect (cons (rs-dlx:row-name a i)
                         (rs-dlx:map-matrix-row #'rs-dlx:column-index a i)))))
  "A list of non-null incidence matrix elements for Sudoku.
List elements are cons cells of the form ‘(ROW . COLUMNS)’ where ROW
is a row name and COLUMNS is a list of column indices of all non-null
matrix elements of this row.")

(defun row-major-index (row column)
  "Return the row-major index of a cell of a Sudoku board.

Arguments ROW and COLUMN are the row index and column index
 of the cell."
  (declare (type fixnum row column))
  (+ (* row 9) column))

(defun make-result (matrix solution)
  "Verify the solution of a Sudoku puzzle and create the result.

First argument MATRIX is the incidence matrix of the Sudoku puzzle.
Second argument SOLUTION is a solution of the Sudoku puzzle.  Value
 is a list of row indices of MATRIX.

Return value is a vector with 81 elements representing the cells of
a Sudoku board in row-major order.  Each vector element is a number
in the range from 1 to 9 inclusive."
  (let ((result (make-array 81 :element-type 'fixnum :initial-element 0)))
    (iter (for index :in solution)
          (multiple-value-bind (row column number)
              (decode-name (rs-dlx:row-name matrix index))
            ;; Check actual solution with initial possibilities.
            (for value = (aref *board* row column))
            (if (if (givenp value)
                    (= number value)
                  (member number value))
                (setf (aref result (row-major-index row column)) number)
              (error 'program-error))))
    (when (some #'zerop result)
      (error 'program-error))
    ;; Return value.
    result))

(defun coerce-result (result result-type)
  "Convert the result of a Sudoku puzzle to a different type."
  (check-type result (vector fixnum 81))
  (ecase result-type
    (list
     (coerce result 'list))
    (string
     (map 'string #'digit-char result))
    (vector
     result)
    (array
     (make-array '(9 9) :element-type 'fixnum :displaced-to result))))

(defun solve* (sequence &key result-type (maximum-number-of-solutions 1) search-tree)
  "Solve a Sudoku puzzle.

Argument SEQUENCE is a sequence of numbers in the range from 1 to 9
 inclusive or characters in the range from ‘1’ to ‘9’ inclusive.  The
 sequence is rearranged to a 9×9 matrix in row-major layout.  The
 number 0, the symbol ‘nil’, the space character ‘ ’, and the
 character ‘.’ \(period\) represent non-given numbers.
Keyword argument RESULT-TYPE determines the data type of a solution.
 Value is either ‘list’, ‘string’, ‘vector’, or ‘array’ to return a
 solution as a list of integers, a string, a vector of integers, or
 a two-dimensional array of integers respectively.  A value of ‘nil’
 means to derive the result type from the type of the SEQUENCE
 argument.
Keyword arguments MAXIMUM-NUMBER-OF-SOLUTIONS and SEARCH-TREE are
 forwarded to the ‘rs-dlx:solve’ function.

Return value is a list of results.  A value of ‘nil’, i.e. the empty
list, means that no solution exists.  Secondary value is the search
tree."
  (check-type sequence sequence)
  (check-type maximum-number-of-solutions (or alexandria:positive-fixnum null))
  (check-type result-type (member nil list string vector array))
  (when (null result-type)
    (setf result-type (etypecase sequence
                        (list 'list)
                        (string 'string)
                        (vector 'vector))))
  (let ((*board* (make-board)))
    ;; Import the board.
    (let ((board (array-displacement *board*))
          (vector (coerce sequence 'vector)))
      (unless (= (length vector) 81)
        (error "Wrong number of elements."))
      (iter (for pos :from 0 :below 81)
            (for value = (ecase (aref vector pos)
                           ((1 #\1) 1)
                           ((2 #\2) 2)
                           ((3 #\3) 3)
                           ((4 #\4) 4)
                           ((5 #\5) 5)
                           ((6 #\6) 6)
                           ((7 #\7) 7)
                           ((8 #\8) 8)
                           ((9 #\9) 9)
                           ;; Empty field.
                           ((nil 0 #\Space #\. #\·) ;middle dot
                            (make-marks))))
            (setf (aref board pos) value)))
    ;; Initial cleanup.
    (iter (for row :from 0 :below 9)
          (iter (for column :from 0 :below 9)
                (for value = (aref *board* row column))
                (when (givenp value)
                  (eliminate value row column))))
    ;; Create the incidence matrix.
    (let ((matrix (rs-dlx:make-matrix 0 324)))
      (iter (for row :from 0 :below 9)
            (iter (for column :from 0 :below 9)
                  (for value = (aref *board* row column))
                  (iter (for number :in (if (givenp value) (list value) value))
                        (for name = (encode-name row column number))
                        (for cell = (assoc name sudoku-matrix-elements))
                        (rs-dlx:add-matrix-row matrix (cdr cell) :name name))))
      ;; Solve the puzzle.
      (multiple-value-bind (solutions search-tree)
          (rs-dlx:solve matrix
                        :maximum-number-of-solutions maximum-number-of-solutions
                        :search-tree search-tree
                        :if-does-not-exist nil
                        :raw t)
        ;; Return values.
        (values
         (mapcar (lambda (solution)
                   (coerce-result (make-result matrix solution) result-type))
                 solutions)
         search-tree)))))

(defun solve (&rest sequences)
  "Solve a Sudoku puzzle.

Arguments are sequences of numbers in the range from 1 to 9 inclusive
 or characters in the range from ‘1’ to ‘9’ inclusive.  All sequences
 are rearranged to a 9×9 matrix in row-major layout.  The number 0,
 the symbol ‘nil’, the space character ‘ ’, and the character ‘.’
 \(period\) represent non-given numbers.

Value is a 9×9 array of integers in the range from 1 to 9 inclusive
which is one possible solution of the Sudoku puzzle."
  (first (solve* (apply #'concatenate 'vector sequences) :result-type 'array)))

;;; sudoku.lisp ends here
