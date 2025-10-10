; ==============================================================================
; | TARTAN.LSP (v4.0 - Universal Layer Fix)                                      |
; |----------------------------------------------------------------------------|
; | Creates a tartan grid by offsetting a selected line or polyline using      |
; | two alternating distances for a specified number of repetitions.           |
; | v4.0: Moves each new object to the correct layer immediately after         |
; |       creation, ensuring compatibility with all versions of AutoCAD.       |
; ==============================================================================

(defun C:TARTAN ( / *error* old_vars ent obj pt_side dist_a dist_b count_x last_ent
                    p1 p2 vec_obj vec_perp vec_pick pt_for_offset ref_pt vla_obj)

  ; --- Custom Error Handler ---
  (defun *error* (msg)
    (if old_vars
      (mapcar 'setvar (mapcar 'car old_vars) (mapcar 'cadr old_vars))
    )
    (if (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*"))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  ; --- Setup ---
  ; Store current system variables to restore later.
  (setq old_vars '(("cmdecho" (getvar "cmdecho"))
                   ("clayer"  (getvar "clayer"))
                  )
  )
  (setvar "cmdecho" 0)

  ; --- User Input ---
  (if
    (and
      (setq ent (entsel "\nSelect line or polyline to offset: "))
      (progn (setq obj (car ent)) t)
      (setq pt_side (getpoint "\nPick a point on the side to offset: "))
      (setq dist_a (getdist "\nEnter offset distance A: "))
      (setq dist_b (getdist "\nEnter offset distance B: "))
      (setq count_x (getint "\nEnter number of A/B repetitions: "))
    )

     ; --- Main Execution Block ---
    (progn
      
      ; --- Layer Management ---
      ; We still ensure the layer exists.
      (if (not (tblsearch "layer" "AR-GRID"))
        (command "-layer" "new" "AR-GRID" "color" 8 "AR-GRID" "")
      )
      
      ; --- Calculate a CONSTANT Direction Vector ---
      (setq p1 (vlax-curve-getStartPoint obj))
      (if (= (vlax-curve-getEndParam obj) 1.0)
          (setq p2 (vlax-curve-getEndPoint obj))
          (setq p2 (vlax-curve-getPointAtParam obj 1.0))
      )
      (setq vec_obj (mapcar '- p2 p1))
      (setq vec_perp (list (- (cadr vec_obj)) (car vec_obj) 0.0))
      (setq vec_pick (mapcar '- pt_side p1))
      (if (< (apply '+ (mapcar '* vec_perp vec_pick)) 0)
        (setq vec_perp (mapcar '- vec_perp))
      )
      
      ; --- Offsetting Loop ---
      (setq last_ent obj)

      (repeat count_x
        ; --- Offset A ---
        (setq ref_pt (vlax-curve-getStartPoint last_ent))
        (setq pt_for_offset (mapcar '+ ref_pt vec_perp))
        (command "._offset" dist_a last_ent pt_for_offset "")
        (setq last_ent (entlast))
        ; Change the new object's layer
        (setq vla_obj (vlax-ename->vla-object last_ent))
        (vla-put-Layer vla_obj "AR-GRID")

        ; --- Offset B ---
        (setq ref_pt (vlax-curve-getStartPoint last_ent))
        (setq pt_for_offset (mapcar '+ ref_pt vec_perp))
        (command "._offset" dist_b last_ent pt_for_offset "")
        (setq last_ent (entlast))
        ; Change the new object's layer
        (setq vla_obj (vlax-ename->vla-object last_ent))
        (vla-put-Layer vla_obj "AR-GRID")
      )
      (princ (strcat "\nSuccessfully created " (itoa (* 2 count_x)) " grid lines on layer AR-GRID."))

    ) ; end progn

    (princ "\n*Script cancelled.*")
  ) ; end if

  ; --- Cleanup ---
  (apply '*error* '("*CANCEL*"))
  (princ)

) ; end defun

(princ "\n\"TARTAN\" command re-loaded (v4.0 final). Type TARTAN to run.")
(princ)