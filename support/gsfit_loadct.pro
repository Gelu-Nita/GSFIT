;+
; NAME:
;   gsfit_loadct
; PURPOSE:
;   Load a GSFIT color table by name, using load_pyct tables or IDL tables.
; CATEGORY:
;   GSFIT
; CALLING SEQUENCE:
;   gsfit_loadct [, name]
; INPUTS:
;   None.
; OPTIONAL (KEYWORD) INPUT PARAMETERS:
;   NAME: color-table name. The default is viridis. Matplotlib-style names and IDL table names are accepted.
; OUTPUTS:
;   None.
; ROUTINES CALLED:
;   gsfit_pyct_names, load_pyct, loadct
; COMMENTS:
;   An unrecognized name loads viridis.
; SIDE EFFECTS:
;   Changes the current color table.
; RESTRICTIONS:
;   None.
; MODIFICATION HISTORY:
;   Written 28-Dec-2026 Gelu M. Nita (gnita@njit.edu)
;-

pro gsfit_loadct,name
  default,name,'viridis'
  pynames=gsfit_pyct_names()
  idx=where(strlowcase(pynames) eq strlowcase(name),count)
  if count gt 0 then begin
    load_pyct,pynames[idx[0]]
    return
  endif
  loadct,get_names=idlnames,/silent
  idlname=name
  if strmid(strupcase(name),0,5) eq 'IDL: ' then idlname=strmid(name,5)
  idx=where(strupcase(idlnames) eq strupcase(idlname),count)
  if count gt 0 then loadct,idx[0],/silent else load_pyct,'viridis'
end
