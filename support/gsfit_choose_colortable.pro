;+
; NAME:
;   gsfit_choose_colortable
; PURPOSE:
;   Let the user choose a GSFIT color table and return the loaded RGB vectors.
; CATEGORY:
;   GSFIT
; CALLING SEQUENCE:
;   gsfit_choose_colortable, rgb [, current=current]
; INPUTS:
;   None.
; OPTIONAL (KEYWORD) INPUT PARAMETERS:
;   CURRENT: current table name used as the chooser default. Updated to the selected name.
; OUTPUTS:
;   RGB: 3 by 256 color table after a successful chooser selection.
; ROUTINES CALLED:
;   gsfit_ct_names, gsfit_loadct, cw_form, tvlct
; COMMENTS:
;   Cancel leaves the current color table and RGB unchanged.
; SIDE EFFECTS:
;   Changes the current color table when the user accepts a selection.
; RESTRICTIONS:
;   None.
; MODIFICATION HISTORY:
;   Written 28-Dec-2026 Gelu M. Nita (gnita@njit.edu)
;-

pro gsfit_choose_colortable,rgb,current=current
  default,current,'viridis'
  names=gsfit_ct_names()
  labels=strjoin(names,'|')
  sel=where(strupcase(names) eq strupcase(current),count)
  if count eq 0 then sel=0 else sel=sel[0]
  desc=['0, DROPLIST, '+labels+', LABEL_LEFT=Color table:, SET_VALUE='+string(sel)+', TAG=ct', $
        '0, BUTTON, OK, QUIT, TAG=OK', $
        '2, BUTTON, Cancel, QUIT, TAG=CANCEL']
  a=cw_form(desc,/column,title='GSFIT Color Table')
  if a.ok then begin
    current=names[a.ct]
    gsfit_loadct,current
    tvlct,rgb,/get
  endif
end
