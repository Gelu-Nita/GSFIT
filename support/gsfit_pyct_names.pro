;+
; NAME:
;   gsfit_pyct_names
; PURPOSE:
;   Return the Matplotlib-style color-table names provided by load_pyct.
; CATEGORY:
;   GSFIT
; CALLING SEQUENCE:
;   names = gsfit_pyct_names()
; INPUTS:
;   None.
; OUTPUTS:
;   NAMES: string array of load_pyct table names.
; ROUTINES CALLED:
;   None.
; COMMENTS:
;   None.
; SIDE EFFECTS:
;   None.
; RESTRICTIONS:
;   None.
; MODIFICATION HISTORY:
;   Written 28-Dec-2026 Gelu M. Nita (gnita@njit.edu)
;-

function gsfit_pyct_names
  return,['viridis','plasma','inferno','magma','cividis']
end
