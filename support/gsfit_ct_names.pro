;+
; NAME:
;   gsfit_ct_names
; PURPOSE:
;   Return the GSFIT color-table chooser names: load_pyct tables followed by IDL tables.
; CATEGORY:
;   GSFIT
; CALLING SEQUENCE:
;   names = gsfit_ct_names()
; INPUTS:
;   None.
; OUTPUTS:
;   NAMES: string array. IDL table names are prefixed with 'IDL: '.
; ROUTINES CALLED:
;   gsfit_pyct_names, loadct
; COMMENTS:
;   None.
; SIDE EFFECTS:
;   None.
; RESTRICTIONS:
;   None.
; MODIFICATION HISTORY:
;   Written 28-Dec-2026 Gelu M. Nita (gnita@njit.edu)
;-

function gsfit_ct_names
  loadct,get_names=idlnames,/silent
  return,[gsfit_pyct_names(),'IDL: '+idlnames]
end
