;; Euclidean Block Distributor for AutoCAD
;;
;; Author: Gemini
;; Date: September 26, 2025
;; Version: 1.9
;;
;; Description:
;; This AutoLISP script defines a new command, "EUCDIST", that distributes a specified
;; number of blocks (X) into a specified number of slots (Y) along a selected line.
;; The distribution pattern is calculated using Bjorklund's algorithm, which generates
;; a maximally even pattern, also known as a Euclidean rhythm.
;;
;; How to Use:
;; 1. Load this file into AutoCAD using the APPLOAD command or by dragging and dropping
;;    it into the drawing window.
;; 2. Type "EUCDIST" in the command line and press Enter.
;; 3. Follow the prompts:
;;    a. Select an instance of the block you want to place.
;;    b. Enter the number of blocks to place (X).
;;    c. Enter the total number of available slots (Y), where Y must be greater than X.
;;    d. Select a line entity in your drawing.
;; 4. The script will then automatically place the blocks along the line according to
;;    the calculated Euclidean pattern.

;; =============================================================================
;; ==                      Helper Functions                                   ==
;; =============================================================================
;; Replicates the (nthcdr n lst) function for compatibility.
;; Returns the remainder of a list after removing the first n elements.
(defun my-nthcdr (n lst)
  (if (> n 0)
    (repeat n
      (setq lst (cdr lst))
    )
  )
  lst
)

;; =============================================================================
;; ==                  Bjorklund's Algorithm Implementation                   ==
;; =============================================================================
;; Generates a Euclidean rhythm pattern as a list of 1s and 0s.
;; This is a corrected, robust implementation.
;;
;; Arguments:
;;   X (integer): The number of pulses (blocks).
;;   Y (integer): The number of steps (slots).
;;
;; Returns:
;;   A list representing the pattern, e.g., '(1 1 0 1 1 0 1 1) for X=6, Y=8.
;;
(defun bjorklund (X Y / pattern remainder temp_pat i to_move final_pattern group item)
  ;; Step 1: Initialize lists of single-item lists
  (setq i 0 pattern '() remainder '())
  (repeat X (setq pattern (cons '(1) pattern)))
  (repeat (- Y X) (setq remainder (cons '(0) remainder)))
  (setq pattern (reverse pattern)
        remainder (reverse remainder))

  ;; Step 2: Recursively combine the lists until one is consumed
  (while (> (length remainder) 1)
    ;; Ensure 'pattern' is the longer list and 'remainder' is the shorter one
    (if (< (length pattern) (length remainder))
        (progn (setq temp_pat pattern)
               (setq pattern remainder)
               (setq remainder temp_pat)))
    
    (setq to_move (length remainder))
    (setq i 0 temp_pat '()) ; This will hold the newly combined groups

    ;; Combine each element of the shorter list with an element from the longer list
    (repeat to_move
      (setq temp_pat (cons (append (nth i pattern) (nth i remainder)) temp_pat))
      (setq i (1+ i))
    )
    (setq temp_pat (reverse temp_pat))

    ;; The new 'remainder' is the leftover part of the OLD longer list
    (setq remainder (my-nthcdr to_move pattern))
    ;; The new 'pattern' is the list of newly combined groups
    (setq pattern temp_pat)
  )

  ;; Step 3: Flatten the resulting list of lists into a single list
  (setq final_pattern '())
  (foreach group (append pattern remainder)
    (foreach item group
      (setq final_pattern (cons item final_pattern))
    )
  )
  (reverse final_pattern)
)


;; =============================================================================
;; ==                         Main AutoCAD Command                            ==
;; =============================================================================
;; Command: EUCDIST
;;
(defun c:EucDist ( / *error* acad_obj doc mspace blk_ent ent_data blk_obj blkname num_blocks num_slots line_ent line_obj pattern line_len interval_len line_ang i current_dist current_pt pt_variant)

  ;; Custom error handler to gracefully exit
  (defun *error* (msg)
    (if (not (member msg '("Function cancelled" "quit / exit abort")))
        (princ (strcat "\nError: " msg)))
    (princ) ; Suppress final error message
  )

  ;; --- Setup Visual LISP environment ---
  (vl-load-com)
  (setq acad_obj (vlax-get-acad-object))
  (setq doc (vla-get-activedocument acad_obj))
  (setq mspace (vla-get-modelspace doc))

  ;; --- User Input ---
  
  ;; Get Block by letting user select an instance
  (while (not blkname)
    (setq blk_ent (car (entsel "\nSelect a block to use as a template: ")))
    (if blk_ent
      (progn
        (setq ent_data (entget blk_ent))
        (if (= (cdr (assoc 0 ent_data)) "INSERT")
          (progn
            (setq blk_obj (vlax-ename->vla-object blk_ent))
            (setq blkname (vla-get-effectivename blk_obj)) ; Use effectivename for dynamic blocks
            (prompt (strcat "\nUsing block: " blkname))
          )
          (princ "\nSelected object is not a block. Please try again.")
        )
      )
      (progn (princ "\nNothing selected. Exiting.") (exit)) ; Exit if user cancels
    )
  )

  ;; Get Number of Blocks (X)
  (setq num_blocks (getint "\nEnter number of blocks to place (X): "))
  (if (or (null num_blocks) (<= num_blocks 0))
    (progn (alert "Invalid number of blocks. Must be a positive integer.") (exit))
  )

  ;; Get Number of Slots (Y)
  (setq num_slots (getint "\nEnter number of total slots (Y): "))
  (if (or (null num_slots) (<= num_slots num_blocks))
    (progn (alert "Number of slots (Y) must be greater than the number of blocks (X).") (exit))
  )

  ;; Get Line Entity and verify it's a line
  (while (not line_ent)
    (setq line_ent (car (entsel "\nSelect a line to distribute blocks along: ")))
    (if (and line_ent (/= (cdr (assoc 0 (entget line_ent))) "LINE"))
      (progn
        (princ "\nSelected object is not a line. Please try again.")
        (setq line_ent nil) ; Reset selection to loop again
      )
    )
    (if (not line_ent) (princ "\nNothing selected. Please select a line."))
  )
  (setq line_obj (vlax-ename->vla-object line_ent))

  ;; --- Calculations and Placement ---
  
  ;; 1. Generate the Euclidean pattern
  (setq pattern (bjorklund num_blocks num_slots))
  (prompt (strcat "\nGenerated pattern: " (vl-princ-to-string pattern)))

  ;; 2. Get line properties
  (setq line_len (vlax-curve-getDistAtParam line_obj (vlax-curve-getEndParam line_obj)))
  (if (> num_slots 1)
    (setq interval_len (/ line_len (float (- num_slots 1))))
    (setq interval_len 0.0) ; Handle case of a single slot
  )
  (setq line_ang (angle (vlax-curve-getStartPoint line_obj) (vlax-curve-getEndPoint line_obj)))

  ;; 3. Iterate through the pattern and insert blocks
  (setq i 0)
  (foreach item pattern
    ;; If the pattern item is 1, place a block
    (if (= item 1)
      (progn
        ;; Calculate the insertion point based on the interval
        (setq current_dist (* i interval_len))
        (setq current_pt (vlax-curve-getPointAtDist line_obj current_dist))
        (setq pt_variant (vlax-3d-point current_pt)) ; Convert LISP point to a VL variant
        
        ;; Use the robust Visual LISP ActiveX method to insert the block.
        (vla-InsertBlock mspace pt_variant blkname 1.0 1.0 1.0 line_ang)
      )
    )
    ;; Move to the next slot index
    (setq i (1+ i))
  )

  (princ) ; Exit quietly
)

(princ "\nEuclidean Block Distributor loaded. Type EUCDIST to run.")
(princ)

