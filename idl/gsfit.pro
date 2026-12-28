;+
; NAME:
;   gsfit
; PURPOSE:
;   Widget interface for fitting EOVSA microwave spectra and for sending the fit list to gsfitview.
; CATEGORY:
;   GSFIT
; CALLING SEQUENCE:
;   gsfit [, nthreads]
; INPUTS:
;   None.
; OPTIONAL (KEYWORD) INPUT PARAMETERS:
;   NTHREADS: number of asynchronous fitting bridges. The default is chosen at startup.
; OUTPUTS:
;   None. The routine creates the GSFIT widget.
; ROUTINES CALLED:
;   gsfit_log2map, gsfit_log2list, gsfit_freqpoltime, gsfitview, gsfitcp, gsfit_energy_computation, eovsa_maps2gsfit, gsfit_readfits
; COMMENTS:
;   Spectra are stored on the full header frequency axis. Each pixel keeps its own fmin and fmax window inside that axis. The file also contains the widget's internal routines.
; SIDE EFFECTS:
;   Changes the working directory while resolving dependencies, then opens a blocking widget.
; RESTRICTIONS:
;   Requires SSW and GX_SIMULATOR. The fitting library is selected through GSFITPATH.
; MODIFICATION HISTORY:
;   Written 5-May-2019 Gelu M. Nita (gnita@njit.edu)
;   8-May-2019 GN: Updated the widget.
;   14-May-2019 GN: Minor updates.
;   27-May-2019 GN: Restructured the package.
;   21-Jun-2019 GN: Updated the Unix distribution.
;   7-Nov-2019 GN: Incremental upgrade.
;   13-Nov-2019 GN: Added import of a sequence of EOVSA FITS maps.
;   10-Mar-2020 GN: Added polarization functionality.
;   20-May-2020 GN: Fixed the comparison of a fit with the direct fast-code spectrum.
;   15-Sep-2020 GN: Fixed a path bug.
;   16-Sep-2020 GN: Fixed a DLL path bug.
;   18-Feb-2021 GN: Stored header frequencies at single precision.
;   25-Jun-2021 GN: Fixed a GX_SIMULATOR dependency.
;   28-Aug-2021 GN: Updated the data-reading routines.
;   16-Sep-2021 GN: Added functionality and fixed minor bugs.
;   17-Feb-2022 GN: Replaced IDL_IDLBridge with the SSW IDL_Bridge object.
;   10-Jun-2022 GN: Minor bug fixes.
;   23-Aug-2022 GN: Several bug fixes.
;   2-Nov-2022 GN: Updated run-time error handling.
;   6-Jan-2023 GN: Fixed free-hand ROI selection.
;   12-Jan-2023 GN: Fixed a gsfit.pro bug.
;   12-Apr-2023 GN: Accommodated alternative fitting DLLs.
;   15-Nov-2023 GN: Fixed tag-name consistency.
;   21-Dec-2023 GN: Changed RMS scaling.
;   2-Mar-2024 GN: Display updates and an error-scaling correction.
;   19-Dec-2024 GN: Added an option to redo fits whose CHISQR is above a threshold.
;   21-Dec-2024 GN: Added user options for redoing fits, and fixed a redo-fit bug.
;   4-Jan-2025 GN: Fixed redoing fits, including a single time frame.
;   15-Jan-2025 GN: Updated refit messages and the default frequency selection.
;   10-Feb-2025 GN: Fixed a bug affecting recompute actions.
;   11-Feb-2025 GN: Minor spelling correction.
;   12-Feb-2025 GN: Fixed a redo-fit bug.
;   1-Sep-2025 GN: Accommodated spatially resolved data errors.
;   11-Nov-2025 GN: Updated gsfit.pro.
;   13-Nov-2025 GN: Updated behavior on Unix systems.
;   7-Dec-2025 GN: Refactored the repository structure.
;   8-Dec-2025 GN: Fixed a fast-code call.
;   15-Dec-2025 GN: Updated GS_FIT_1D and the fast-code selection routines.
;   19-Dec-2025 GN: Updated fast-code and fitting-library selection.
;   22-Oct-2026 GN: Resolve gsfit_freqpoltime at startup.
;   28-Dec-2026 GN: Cap the number of pixels sent to one fitting task, allow refit of unfitted pixels, add auto-range margins, and switch the default color table to viridis.
;-

function gsfit_nmax,state
  nmax=400L
  if tag_exist(state,'wnmax') then begin
    widget_control,state.wnmax,get_value=nmax
  endif else if tag_exist(state,'nmax') then nmax=state.nmax
  return,long(nmax)>1
end

pro gsfit_add_chunked_task,state,idx,t,fmin,fmax,nmax=nmax
  if n_elements(idx) eq 0 then return
  default,nmax,gsfit_nmax(state)
  nmax=long(nmax)>1
  npix=n_elements(idx)
  for k=0L,npix-1,nmax do begin
    k1=((k+nmax-1)<(npix-1))
    state.fittasks->add,{id:state.fittasks.count(),idx:reform(idx[k:k1]),t:t,fmin:fmin,fmax:fmax,status:'pending'}
  endfor
end

function gsfit_autorange,values,log=log,margin=margin
  default,margin,0.05
  v=values[where(finite(values),count)]
  if count eq 0 then return,keyword_set(log)?[1d-3,1d0]:[0d0,1d0]
  if keyword_set(log) then begin
    v=v[where(v gt 0,count)]
    if count eq 0 then return,[1d-3,1d0]
    r=minmax(alog10(v))
    d=(r[1]-r[0])*margin
    if d eq 0 then d=margin
    return,10^(r+[-d,d])
  endif
  r=minmax(v)
  d=(r[1]-r[0])*margin
  if d eq 0 then d=(abs(r[0])*margin)>1d-6
  return,r+[-d,d]
end

pro gsfit_fit2guess,state
  widget_control,state.wfitpix ,get_value=fit_idx
  if ~state.fit->IsEmpty() and fit_idx gt 0 then begin
    fit=state.fit(fit_idx-1)
    pnames=strupcase(strcompress((state.header.info.parms_in.name),/rem))
    pinput=state.header.info.parms_in.guess
    fnames=tag_names(fit)
    pinput[where(pnames eq 'N_NTH')]=fit.(where(fnames eq 'N_NTH'))*1d-7
    pinput[where(pnames eq 'B')]=fit.(where(fnames eq 'B'))*1d-2
    pinput[where(pnames eq 'THETA')]=fit.(where(fnames eq 'THETA'))
    pinput[where(pnames eq 'DELTA')]=fit.(where(fnames eq 'DELTA'))
    pinput[where(pnames eq 'N_TH')]=fit.(where(fnames eq 'N_TH'))*1d-9
    pinput[where(pnames eq 'E_MAX')]=fit.(where(fnames eq 'E_MAX'))
    pinput[where(pnames eq 'T_E')]=fit.(where(fnames eq 'T_E'))*1e-6
    
    idx=where(pnames eq 'N_NTH2', count)
    if count gt 0 then begin
      pinput[where(pnames eq 'N_NTH2')]=fit.(where(fnames eq 'N_NTH2'))*1d-7
      pinput[where(pnames eq 'B2')]=fit.(where(fnames eq 'B2'))*1d-2
      pinput[where(pnames eq 'THETA2')]=fit.(where(fnames eq 'THETA2'))
      pinput[where(pnames eq 'DELTA2')]=fit.(where(fnames eq 'DELTA2'))
      pinput[where(pnames eq 'N_TH2')]=fit.(where(fnames eq 'N_TH2'))*1d-9
    end
    
    state.header.info.parms_in.guess=pinput
    widget_control,state.lib.wGuessParms,set_value=pinput
  end
end


pro gsfit_fastcode_update,state,fit=fit,parms=parms,nparms=nparms,rparms=rparms,rowdata=rowdata,fastcode_execute=fastcode_execute
widget_control,state.wfastcode_select,get_uvalue=fastcode
if size(fastcode,/tname) eq 'STRUCT' then begin
  Npix=1l
  Nvox=n_elements(state.header.parnames) gt 8 ? 2L : 1l
  Nfreq=fastcode.pixdim[0]
  freq=minmax(state.header.freq)*1d9
  logfreqrange=alog10(freq)
  df=(logfreqrange[1]-logfreqrange[0])/(nfreq-1)
  logfreq=logfreqrange[0]+findgen(nfreq)*df
  fastcode.spectrum.x.axis=10^logfreqrange
  names=strupcase(strcompress(fastcode.parms.name,/rem))
  ninput=state.header.info.nparms.value
  nnames=strupcase(strcompress((state.header.info.nparms.name),/rem))
  parms=fastcode.losparms[*,0:Nvox-1,*]
  
  if tag_exist(fastcode,'nparms') then begin
    nparms=fastcode.nparms.value
    nnparms=strcompress(fastcode.nparms.name,/rem)
    idx=where(nnparms eq 'N_pix',count)
    if count eq 1 then nparms[idx]=Npix
    idx=where(nnparms eq 'N_vox',count)
    if count eq 1 then nparms[idx]=Nvox
    idx=where(nnparms eq 'N_freq',count)
    if count eq 1 then nparms[idx]=Nfreq
    pk_idx=where(nnparms eq 'PK_key',pk_count)
    if pk_count eq 1 then begin
      idx_code=where(nnames eq 'ANGULARCODE',count_code)
      if count_code then begin
        nparms[pk_idx]=ninput[idx_code]
      endif
    endif
    fastcode.nparms.value=nparms
  endif
 

  rnames=strupcase(strcompress((state.header.info.rparms.name),/rem))
  rinput=state.header.info.rparms.value
  pnames=strupcase(strcompress((state.header.info.parms_in.name),/rem))
  pinput=state.header.info.parms_in.guess
  arcsec2cm=7.27d7
  
  if tag_exist(fastcode,'rparms') then begin
    rparms=fastcode.rparms.value
    nrparms=strcompress(fastcode.rparms.name,/rem)
    idx=where(nrparms eq 'dS',count)
    if count eq 1 then begin
      idx_ds=where(rnames eq 'PIXELAREA',count)
      if count then rparms[idx]=rinput[idx_ds]*(arcsec2cm^2)
    endif
    idx=where(nrparms eq 'f_min',count)
    if count eq 1 then rparms[idx]=freq[0]
    idx=where(nrparms eq 'df',count)
    if count eq 1 then rparms[idx]=df
    fastcode.rparms.value=rparms
  endif
  
  vox1=Nvox-1
  vox2=Nvox-2
  
  for i=0,n_elements(names)-1 do begin
    case names[i] of
      'DS':begin 
             idx=where(rnames eq 'PIXELAREA',count)
             if count then parms[*,*,i]=rinput[idx]*(arcsec2cm^2)
           end  
      'DR':begin 
             idx=where(rnames eq 'LOSDEPTH',count)
             if count then parms[*,*,i]=rinput[idx]*arcsec2cm
           end  
      'T_0':begin 
              idx=where(pnames eq 'T_E',count)
              if count then parms[*,*,i]=pinput[idx]*1e6
            end   
      'EMIN':begin 
              idx=where(rnames eq 'E_MIN',count)
              if count then parms[*,*,i]=rinput[idx]
             end  
      'EMAX':begin 
               idx=where(pnames eq 'E_MAX',count)
               if count then parms[*,*,i]=pinput[idx]
             end 
      'DELTA1':begin 
                idx=where(pnames eq 'DELTA',count)
                if count then begin
                  parms[*,vox1,i]=pinput[idx]
                  parms[*,vox1,where(names eq 'DIST_E')]=3
                endif
                idx=where(pnames eq 'DELTA2',count)
                if count then begin
                  parms[*,vox2,i]=pinput[idx]
                  parms[*,vox2,where(names eq 'DIST_E')]=3
                endif
               end
      'KAPPA':begin
                idx=where(pnames eq 'KAPPA',count)
                if count then begin
                  parms[*,vox1,i]=pinput[idx]
                  parms[*,vox1,where(names eq 'DIST_E')]=6
                endif
                idx=where(pnames eq 'KAPPA2',count)
                if count then begin
                  parms[*,vox2,i]=pinput[idx]
                  parms[*,vox2,where(names eq 'DIST_E')]=6
                endif
               end            
      'N_0': begin 
              idx=where(pnames eq 'N_TH',count)
              if count then parms[*,vox1,i]=pinput[idx]*1d9
              idx=where(pnames eq 'N_TH2',count)
              if count then parms[*,vox2,i]=pinput[idx]*1d9
             end 
      'N_B':begin 
              idx=where(pnames eq 'N_NTH',count)
              if count then parms[*,vox1,i]=pinput[idx]*1d7 
              idx=where(pnames eq 'N_NTH2',count)
              if count then parms[*,vox2,i]=pinput[idx]*1d7
            end  
      'B':begin 
           idx=where(pnames eq 'B',count)
           if count then parms[*,vox1,i]=pinput[idx]*100
           idx=where(pnames eq 'B2',count)
           if count then parms[*,vox2,i]=pinput[idx]*100
          end 
      'THETA':begin 
                idx=where(pnames eq 'THETA',count)
                if count then parms[*,vox1,i]=pinput[idx]
                idx=where(pnames eq 'THETA2',count)
                if count then parms[*,vox2,i]=pinput[idx]
              end  
      'F_MIN':begin
                parms[*,*,i]=freq[0]
              end  
      'DF':   begin
               parms[*,*,i]=df
              end  
      'DIST_ANG': begin 
                   idx=where(nnames eq 'ANGULARCODE',count)
                   if count then parms[*,*,i]=keyword_set(pk_count)?0:ninput[idx]
                  end 
      else:
    endcase
  endfor
  if size(fit,/tname) eq 'STRUCT' then begin
    pnames=tag_names(fit)
    for i=0,n_elements(pnames)-1 do begin
      case pnames[i] of
        'T_E':begin
          te_idx=where(names eq 'T_0',count)
          if count then parms[*,*,te_idx]=fit.(i)
        end
        'E_MAX':begin
          emax_idx=where(names eq 'EMAX',count)
          if count then parms[*,*,emax_idx]=fit.(i)
        end
        'DELTA':begin
          delta_idx=where(names eq 'DELTA1',count)
          if count then parms[*,vox1,delta_idx]=fit.(i)
          en_idx=where(names eq 'DIST_E',count)
          if count then parms[*,vox1,en_idx]=3
        end
        'DELTA2':begin
          delta_idx=where(names eq 'DELTA1',count)
          if count then parms[*,vox2,delta_idx]=fit.(i)
          en_idx=where(names eq 'DIST_E',count)
          if count then parms[*,vox2,en_idx]=3
        end
        'KAPPA':begin
          kappa_idx=where(names eq 'KAPPA',count)
          if count then parms[*,vox1,kappa_idx]=fit.(i)
          en_idx=where(names eq 'DIST_E',count)
          if count then parms[*,vox1,en_idx]=6
        end
        'KAPPA2':begin
          kappa_idx=where(names eq 'KAPPA',count)
          if count then parms[*, vox2,kappa_idx]=fit.(i)
          en_idx=where(names eq 'DIST_E',count)
          if count then parms[*,vox2,en_idx]=6
        end
        'N_TH':begin
          nth_idx=where(names eq 'N_0',count)
          if count then parms[*,vox1,nth_idx]=fit.(i)
        end
        'N_TH2':begin
          nth_idx=where(names eq 'N_0',count)
          if count then parms[*,vox2,nth_idx]=fit.(i)
        end
        'N_NTH':begin
          nb_idx=where(names eq 'N_B',count)
          if count then parms[*,vox1,nb_idx]=fit.(i)
        end
        'N_NTH2':begin
          nb_idx=where(names eq 'N_B',count)
          if count then parms[*,vox2,nb_idx]=fit.(i)
        end
        'B':begin
          b_idx=where(names eq 'B',count)
          if count then parms[*,vox1,b_idx]=fit.(i)
        end
        'B2':begin
          b_idx=where(names eq 'B',count)
          if count then parms[*,vox2,b_idx]=fit.(i)
        end
        'THETA':begin
          theta_idx=where(names eq 'THETA',count)
          if count then parms[*,vox1,theta_idx]=fit.(i)
        end
        'THETA2':begin
          theta_idx=where(names eq 'THETA',count)
          if count then parms[*,vox2,theta_idx]=fit.(i)
        end
        else:
      endcase
    endfor
  end  
  rparms=tag_exist(fastcode,'rparms')?fastcode.rparms.value:!Null
  nparms=tag_exist(fastcode,'nparms')?fastcode.nparms.value:!Null
  rowdata=fastcode.rowdata
  fastcode_execute=fastcode.execute
  
end  
end

pro gsfit_draw,state,draw
  if ~ptr_valid(state.pmaps) or ~keyword_set(draw) then return
  tvlct,rgb_curr,/get
  psave=!p
  widget_control,state.wPalette,get_uvalue=rgb
  tvlct,rgb
  widget_control,state.wBackground,get_value=back_select
  if back_select[0] then gx_rgb_white2black
  
  
  cmdot = STRING([183B]) ; Middle dot
  cbullet = STRING([149B]) ; Bullet
  ctab = STRING([9B]) ; tab
  ccr = STRING(13B) ; Carriage Return
  clf = STRING([10B]) ; line feed
  pm= STRING([177B])


  geometry=widget_info(state.wDataMap,/geometry)


  widget_control,state.wdatamap,get_value=wdatamap
  widget_control,state.wspectrum.plot,get_value=wspectrum
  widget_control,state.wtime,get_value=time_idx
  widget_control,state.wfreq,get_value=freq_idx
  pol_idx=widget_info(state.wpol,/droplist_select)
  widget_control,state.wx,get_value=i,get_uvalue=xpix
  widget_control,state.wy,get_value=j,get_uvalue=ypix

  freq= state.header.freq
  widget_control,state.wspectrum.charsize, get_value=charsize
  !p.multi=0
  if (draw ne 0) then begin
    ;wset,state.wPixMap
    wset,wdatamap
    sz=size((*state.pmaps))
    sz_data=size((*state.pmaps).data)
    sz_rms=size((*state.pmaps).rms)
    has_rms_map=sz_rms[0] eq sz_data[0]
    npol=sz[2]
    if npol eq 2 then begin
      if pol_idx eq 0 then begin
        displaymap=(*state.pmaps)[freq_idx, 0,time_idx]
        splitid=strsplit(displaymap.id,/extract)
        id=splitid[0]+' ('+((*state.pmaps)[0, 0,time_idx]).stokes+'+'+((*state.pmaps)[0, 1,time_idx]).stokes+')'
        if n_elements(splitid) gt 2 then id=strjoin([id,' ',splitid[2:*]])
        displaymap.id=id
        displaymap.data=((*state.pmaps)[freq_idx, 0,time_idx].data+(*state.pmaps)[freq_idx, 1,time_idx].data)
        spectrum=((*state.pmaps)[*, 0,time_idx]).data>0+((*state.pmaps)[*, 1,time_idx]).data>0
        err=has_rms_map?((*state.pmaps)[*, 0,time_idx]).rms>0+((*state.pmaps)[*, 1,time_idx]).rms>0$
            :((*state.pmaps).rms)[*, 0,time_idx]>0+((*state.pmaps).rms)[*, 1,time_idx]>0
      endif else begin
        displaymap=(*state.pmaps)[freq_idx, pol_idx-1,time_idx]
        spectrum=((*state.pmaps)[*, pol_idx -1,time_idx]).data>0
        err=has_rms_map?((*state.pmaps)[*, pol_idx-1,time_idx]).rms>0$
           :((*state.pmaps).rms)[*, pol_idx-1,time_idx]>0
      endelse
    endif else begin
      displaymap=(*state.pmaps)[freq_idx, pol_idx,time_idx]
      spectrum=((*state.pmaps)[*, pol_idx ,time_idx]).data>0
      err=has_rms_map?((*state.pmaps)[*, pol_idx ,time_idx]).rms>0$
           :((*state.pmaps).rms)[*, pol_idx ,time_idx]>0
    endelse
      
      
      
    widget_control,state.wspectrum.threshold,get_value=apply_threshold
    if apply_threshold[0] then begin
      if npol gt 1 then begin
        if pol_idx eq 0 then begin
          mask = total(total((*state.pmaps)[*, * ,time_idx].data,/nan,3),/nan,3) gt (state.header.info.rparms.value)[2]
        endif else mask = total((*state.pmaps)[*, pol_idx-1 ,time_idx].data,/nan,3) gt (state.header.info.rparms.value)[2]
      endif else mask = total((*state.pmaps)[*, pol_idx ,time_idx].data,/nan,3) gt (state.header.info.rparms.value)[2]
      displaymap.data*=mask
    end
    ;code added to bypass the situation of having a displaymap with all NaNs
     nan_idx=where(finite(displaymap.data) eq 0,count_nan)
     if count_nan gt 0 then displaymap.data[nan_idx]=0
    ;end of NaN fix
    plot_map,displaymap,title=displaymap.id,grid=10,/limb,/cbar,charsize=charsize,xrange=state.ppd_data_xrange,yrange=state.ppd_data_yrange
    if ~state.xroi.IsEmpty() then begin 
      xroi=state.xroi.ToArray()
      yroi=state.yroi.ToArray()
      plots,xroi,yroi,color=255
    endif
    g={x:!x,y:!y,z:!z,p:!p}
    widget_control,state.wdatamap,set_uvalue=g   
    oplot,xpix[[i,i]],!y.crange,linesty=2,color=250
    oplot,!x.crange,ypix[[j,j]],linesty=2,color=250
    
    widget_control,state.wxlabel,set_value=string(xpix[i],i,format="('CURSOR X:',f7.2,' arcsec [',i3,']')")
    widget_control,state.wylabel,set_value=string(ypix[j],j,format="('CURSOR Y:',f7.2,' arcsec [',i3,']')")

    wset,wspectrum
    erase,0

    widget_control,state.wx,get_value=i
    widget_control,state.wy,get_value=j
    spectrum=reform(spectrum[i,j,*])
    rmsweight=state.header.info.rms
    err_spectrum=has_rms_map? reform((err[i,j,*]+rmsweight*median(err[i,j,*])/freq)) $
                :(err+rmsweight*median(err)/freq)
    
    total_flux=total(spectrum,/nan)
    widget_control,state.wspectrum.totalflux,set_value=total_flux
    
    widget_control,state.wspectrum.fixed,get_value=fixed
    xrange=gsfit_autorange(freq,/log)
    if fixed[0] then widget_control,state.wspectrum.range,get_value=yrange $
    else yrange=gsfit_autorange(spectrum,/log)
    widget_control,state.wfastcode_overplot,get_value=fastcode_over
    legend=[]      
    if total_flux gt 0 then begin 
      plot,freq,spectrum,/xlog,/ylog,/xsty,/ysty,psym=2,xrange=xrange,yrange=yrange,$
        xtitle='Frequency (GHz)',ytitle='Flux [sfu]',title=string(i,j,format="('Flux [',i3,',',i3,']')"),ymargin=[6,6],charsize=charsize
      oploterr, freq, spectrum, err_spectrum, psym=3, hatlength=2, errcolor=255
      oplot,freq[[freq_idx,freq_idx]],10^!y.crange,linesty=2,color=250
      
      if fastcode_over[0] eq 1 then begin
        gsfit_fastcode_update,state,parms=parms,nparms=nparms,rparms=rparms,rowdata=rowdata,fastcode_execute=fastcode_execute
        if size(fastcode_execute,/tname) eq 'STRING' then begin
          res=execute(fastcode_execute)
          guess_freq=reform(datain[0,*])
          guess_flux=pol_idx eq 0?reform(rowdata[*,*,0,0]+rowdata[*,*,1,0]):reform(rowdata[*,*,pol_idx-1,0])
          oplot,guess_freq,guess_flux,color=100
          fmin=widget_info(state.wMinFreq,/droplist_select)
          fmax=widget_info(state.wMaxFreq,/droplist_select)
          guess_flux=spline(guess_freq,guess_flux,freq)
          CHISQR=total(((spectrum-guess_flux)/err_spectrum)^2,/double)/(2*n_elements(freq)-(state.header.info.nparms.value)[0])
          if back_select[1] then begin
           al_legend,string(CHISQR,format="('Guess  CHISQR=',g0)"),/top,/left,charsize=1.5*charsize,textcolor=0,box=0,back='grey'
          endif else $
           al_legend,string(CHISQR,format="('Guess  CHISQR=',g0)"),/top,/left,charsize=1.5*charsize,textcolor=100,box=0
        end
      endif
    endif
     
    if n_elements(yrange) eq 0 then begin
      widget_control,state.wspectrum.range,set_value=10^!y.crange
    endif


    l=state.fit
    if ~l.IsEmpty() then begin
      filter=(l.Filter(Lambda(l,x,y,t:l.x eq x and l.y eq y and l.t eq t),i,j,time_idx))
      match=l.where(filter.toarray(),count=count)
      widget_control,state.wfitpix,set_value=(count gt 0)?match[0]+1:0
      color=[150,50,200]
      if count gt 0 then begin
        idx=match[0]
        fit=state.fit(idx)
        if npol eq 2 then begin
          if pol_idx ne 0 then begin
            specfit=fit.specfit[fit.fmin:fit.fmax,pol_idx-1]
          endif else specfit=total(fit.specfit[fit.fmin:fit.fmax,*],2)
        endif else specfit=fit.specfit[fit.fmin:fit.fmax]
        oplot,freq[fit.fmin:fit.fmax],specfit,color=color[pol_idx],thick=2
         
        if fastcode_over[0] eq 2 then begin 
            gsfit_fastcode_update,state,fit=fit,parms=parms,nparms=nparms,rparms=rparms,rowdata=rowdata,fastcode_execute=fastcode_execute
            if size(fastcode_execute,/tname) eq 'STRING' then begin
              res=execute(fastcode_execute)
              fast_freq=reform(datain[0,*])
              fast_flux=pol_idx eq 0?(reform(rowdata[*,*,0,0]+rowdata[*,*,1,0])):reform(rowdata[*,*,pol_idx-1,0])
              oplot,fast_freq,fast_flux,color=250,thick=2
              fit_flux=spline(fast_freq,fast_flux,freq)
  
              nfreq=n_elements(freq)
              specfit_flux=(pol_idx eq 0) ? total(reform(fit.specfit,nfreq,npol),2):fit.specfit[*,pol_idx-1]
              CHISQR=total(((spectrum-specfit_flux)/err_spectrum)^2,/double)/(2*n_elements(freq)-(state.header.info.nparms.value)[0])
              fcCHISQR=total(((spectrum-fit_flux)/err_spectrum)^2,/double)/(2*n_elements(freq)-(state.header.info.nparms.value)[0])
              if back_select[1] then begin
                al_legend,[string(CHISQR,format="('Fit CHISQR=',g0)"),string(fcCHISQR,format="('Fast Code  CHISQR=',g0)")],/top,/left,$
                        charsize=1.5*charsize,textcolor=0,box=0,spacing=2,back='grey'
              endif else $
                al_legend,[string(CHISQR,format="('Fit CHISQR=',g0)"),string(fcCHISQR,format="('Fast Code  CHISQR=',g0)")],/top,/left,$
                        charsize=1.5*charsize,textcolor=250,box=0,spacing=2         
           end
        end
         
         
         c_parm=200
         tags=tag_names(fit)
         idx=where(tags eq 'T_E',count)
         if count then fit.(idx)*=1e-6
         idx=where(tags eq 'errT_E',count)
         if count then fit.(idx)*=1e-6
         
         for k=0,n_elements(state.header.parnames)-1 do begin
          idx=where(tags eq strcompress(strupcase(state.header.parnames[k]),/rem),count1)
          erridx=where(tags eq strcompress(strupcase(state.header.errparnames[k]),/rem),count2)
          if count1 gt 0 and count2 gt 0 then begin
            case state.header.parnames[k] of
              'CHISQR':begin
                        parmstr=str_replace(str_replace(str_replace(strcompress(string(state.header.parnames[k],fit.(idx),state.header.errparnames[k],fit.(erridx),state.header.errunits[k],format="(a10,'=',g16.3,' (Avg. ',a10,'=',g16.3,a10,')')")),'+0','+'),'+0','+'),'e+','x10^')
                       end
            else:parmstr=str_replace(str_replace(str_replace(str_replace(str_replace(strcompress(string(state.header.parnames[k],fit.(idx),fit.(erridx),state.header.units[k],format="(a10,'=(',g16.3,'!N!9+!3',g16.3,'!N)',a10)")),'+0','+'),'+0','+'),'^','!E'),'e+','x10!U'),'e-','x10!U-')
            endcase
          end
          legend=[legend,parmstr]
         endfor
         if back_select[1] then begin
          al_legend,legend,/bottom,/left,charsize=1.5*charsize,textcolor=0,spacing=2,box=0,back='grey'
         endif else al_legend,legend,/bottom,/left,charsize=1.5*charsize,textcolor=c_parm,spacing=2,box=0
    end
    tvlct,rgb_curr
    !p=psave
  end
 end 
end

function gsfit_unfitted_idx,fits,nfits,nx,ny,t,mask
  fitted=bytarr(nx,ny)
  if nfits gt 0 then begin
    ft=where(fits.t eq t,c)
    if c gt 0 then fitted[fits[ft].x,fits[ft].y]=1
  endif
  return,where(mask eq 1 and fitted eq 0, count)
end

pro gsfit_refit,state,start=start
 nfits=state.fit.count()
 if ptr_valid(state.pmaps) then begin
   sz=size((*state.pmaps).data)
   nx=sz[1]
   ny=sz[2]
   nf=sz[3]
   np=sz[4]
   nt=sz[5]
 endif else begin
   answ=dialog_message('No data maps uploaded yet, nothing to be done!',/info)
   return
 endelse
 widget_control,state.wxlabel,get_value=x0
 widget_control,state.wx,get_value=x
 x0=strmid(x0,9)
 widget_control,state.wylabel,get_value=y0
 widget_control,state.wy,get_value=y
 y0=strmid(y0,9)
 widget_control,state.wtime,get_value=t
 t0=state.header.time[t]+string(t,format="(' [',I0,']')")
 freq=state.header.freq
 fits=nfits gt 0?state.fit.ToArray():0
 flabels=string(freq[0],format="(f5.2,' GHz')")
 for i=1,n_elements(freq)-1 do begin
   flabels=flabels+'|'+string(freq[i],format="(f5.2,' GHz')")
 endfor
 tlabels=state.header.time[0]+string(0,format="(' [',I0,']')")
 for i=1,nt-1 do begin
   tlabels=tlabels+'|'+state.header.time[i]+string(i,format="(' [',I0,']')")
 endfor
 if nfits gt 0 then begin
   chisqr=fits.chisqr
   good=where(chisqr gt 0,count)
   if count gt 0 then chisqr=chisqr[good]
   fit_info=strcompress(string([nfits,minmax(chisqr)],format="(i10,' computed solutions with CHISQ ranging from ',g0,' to ',g0)"))
   chisqr_default=median(chisqr)
 endif else begin
   chisqr=0
   fit_info='No computed solutions yet'
   chisqr_default=0
 endelse
 roi_mask=bytarr(nx,ny)
 if state.xroi.Count() gt 1 then begin
   xroi=state.xroi.ToArray()
   yroi=state.yroi.ToArray()
   widget_control,state.wx,get_uvalue=xpix
   widget_control,state.wy,get_uvalue=ypix
   idx=polyfillv(floor((xroi-xpix[0])/(xpix[1]-xpix[0])),floor((yroi-ypix[0])/(ypix[1]-ypix[0])),nx,ny)
   if n_elements(idx) gt 0 then roi_mask[idx]=1
   ij=array_indices([nx,ny],idx,/dim)
   roi_count=0
   inroi=[]
   if nfits gt 0 then begin
     match=bytarr(n_elements(fits))
     for k=0, n_elements(fits)-1 do begin
       idx=where(fits[k].x eq ij[0,*] and fits[k].y eq ij[1,*],c)
       if c gt 0 then match[k]=1
     endfor
     roi_idx=where(match eq 1, roi_count)
     if roi_count gt 0 then inroi=fits[roi_idx]
   endif
   roi_info=strcompress(string(roi_count,nt, format="(i10,' computed solutions inside the selected ROI and ',i0, ' time frames')"))
   if roi_count gt 0 then begin
     minfreq=min(inroi.fmin)
     maxfreq=max(inroi.fmax)
   endif else begin
     minfreq=widget_info(state.wMinFreq,/droplist_select)
     maxfreq=widget_info(state.wMaxFreq,/droplist_select)
   endelse
 endif else begin
   roi_info='No ROI selected'
   roi_count=0
   minfreq=widget_info(state.wMinFreq,/droplist_select)
   maxfreq=widget_info(state.wMaxFreq,/droplist_select)
 endelse
 desc=[$
                   '0, BASE,, Column, FRAME', $
                   '1, BASE,, Row, FRAME', $
                   '2, LABEL, Cursor X= '+x0+', left',$
                   '1, BASE,, Row, FRAME', $
                   '2, LABEL, Cursor Y= '+y0+', left',$
                   '1, BASE,, Row, FRAME', $
                   '2, LABEL, Frame  T= '+t0+', left', $
                   '1, BASE,, Row, FRAME', $
                   '2, LABEL, '+fit_info+', left',$
                   '1, BASE,, Row, FRAME', $
                   '2, LABEL,'+roi_info+', CENTER',$
                   '1, BASE,, Row, FRAME', $
                   '0, FLOAT, '+string(chisqr_default,format="(g0)")+', LABEL_LEFT=Redo fits for CHISQR above, WIDTH=6, TAG=chisqr',$
                   '2, INTEGER, '+string(gsfit_nmax(state),format="(i0)")+',Label_LEFT=Maximum number of pixels per task, WIDTH=6, TAG=nmax',$
                   '1, BASE,, Row, FRAME', $
                   '0, Droplist,'+tlabels +',LABEL_LEFT= Min time range:,set_value='+string(0)+', TAG=tmin',$
                   '2, Droplist,'+tlabels +', LABEL_LEFT= Max time range:, set_value='+string(nt-1)+',TAG=tmax',$
                   '1, BASE,, Row, FRAME', $
                   '0, Droplist,'+flabels +',LABEL_LEFT= Min freq. range:,set_value='+string(minfreq)+', TAG=fmin',$
                   '2, Droplist,'+flabels +', LABEL_LEFT= Max freq. range:, set_value='+string(maxfreq)+',TAG=fmax',$
                   '1, BASE,, Row, FRAME', $
                   '2, BUTTON, Recompute solution for selected pixel|Recompute solutions inside the selected ROI and time range|Recompute all solutions in the selected time range, Exclusive, Column,SET_VALUE='+(roi_count gt 0 or state.xroi.Count() gt 1?'1':'0')+',LABEL_LEFT='', TAG=redo', $
                   '1, BASE,, ROW,Frame', $
                   '2, BUTTON, Also fit pixels with no solution, LABEL_LEFT=, SET_VALUE='+string(nfits eq 0)+', TAG=unfitted',$
                   '1, BASE,, ROW,Frame', $
                   '2, BUTTON, Replace solution anyway|Replace solution only if new CHISQR is smaller,Exclusive,SET_VALUE='+string(state.replace_if_better)+',LABEL_LEFT='', TAG=replace', $
                   '1, BASE,, ROW,Frame', $
                   '2, BUTTON, Enqueue and Wait|Enqueue and Process|Save Task List, Exclusive, Row,SET_VALUE=0,LABEL_LEFT='', TAG=start', $
                   '1, BASE,, ROW,Frame', $
                   '0, BUTTON, OK, QUIT, TAG=OK', $
                   '2, BUTTON, Cancel, QUIT, TAG=CANCEL']
  a = CW_FORM(desc, /COLUMN,title='CHISQR Threshold Refit Selection')
  if a.ok then begin
    state.replace_if_better=a.replace
    queued=0
    tmin=min([a.tmin,a.tmax],max=tmax)
    if a.redo eq 0 then begin
      img=bytarr(nx,ny)
      img[x,y]=1
      task_idx=where(img eq 1)
      gsfit_add_chunked_task,state,reform(task_idx),t,a.fmin,a.fmax,nmax=a.nmax
      queued=1
    endif else begin
      if a.redo eq 1 then begin
        if state.xroi.Count() le 1 then begin
          answ=dialog_message('No ROI Selected, nothing to be done!',/info)
          return
        endif
        if roi_count eq 0 and ~a.unfitted then begin
          answ=dialog_message('No solution inside the selected ROI and time range, nothing to be done!',/info)
          return
        endif
        workfits=roi_count gt 0?inroi:0
        mask=roi_mask
      endif else begin
        workfits=fits
        mask=bytarr(nx,ny)+1b
      endelse
      have_fits=(a.redo eq 2)?(nfits gt 0):(roi_count gt 0)
      if have_fits then begin
        good=where(workfits.chisqr ge a.chisqr,count)
        if count gt 0 then begin
          workfits=workfits[good]
          hist=histogram([workfits.t],loc=loc,reverse=R,min=tmin,max=tmax)
          for i=0,n_elements(loc)-1 do begin
           if R[i] ne R[i+1] then begin
            idx=[R[R[I] : R[i+1]-1]]
            img=bytarr(nx,ny)
            img[workfits[idx].x,workfits[idx].y]=1
            gsfit_add_chunked_task,state,reform(where(img eq 1)),loc[i],a.fmin,a.fmax,nmax=a.nmax
            queued=1
           endif
          end
        endif
      endif
      if a.unfitted then begin
        for tt=tmin,tmax do begin
          uidx=gsfit_unfitted_idx(fits,nfits,nx,ny,tt,mask)
          if n_elements(uidx) gt 0 and uidx[0] ge 0 then begin
            gsfit_add_chunked_task,state,reform(uidx),tt,a.fmin,a.fmax,nmax=a.nmax
            queued=1
          endif
        endfor
      endif
      if ~queued then answ=dialog_message('No solution above selected CHISQR threshold and no unfitted pixels selected, nothing to be done!',/info)
    endelse
    if queued then begin
      gsfit_update_queue,state
      if a.start eq 1 then widget_control,state.wStart,send_event={id:0l,top:0l,handler:0l,select:1},/set_button
    endif
  endif
end


pro gsfit_schedule,state,task,start=start
  if ~ptr_valid(state.pmaps) then return
  default,start,0
  bridges=state.bridges->Get(/all,count=count)
  sz=size((*state.pmaps).data)
  if ~tag_exist(task,'idx') then begin
    idx=reform(lindgen(sz[1]*sz[2]),sz[1],sz[2])
    idx=idx[task.x0:task.x0+task.nx-1,task.y0:task.y0+task.ny-1]
    idx=reform(idx,n_elements(idx))
  endif else idx=task.idx
  lidx=objarr(count)
  for i=0,count-1 do lidx[i]=list()
  k=0
  for i=0,n_elements(idx)-1 do begin
    lidx[k]->add,idx[i]
    k=k eq count-1?0:k+1
  endfor
  nmax=gsfit_nmax(state)
  for i=0,task.nt-1,task.dt do begin
    for j=0,count-1 do begin
      if ~lidx[j].IsEmpty() then gsfit_add_chunked_task,state,reform(lidx[j]->ToArray()),task.t0+i,task.fmin,task.fmax,nmax=nmax
    endfor
  endfor
  gsfit_update_queue,state
  obj_destroy,lidx
  if start eq 1 then widget_control,state.wStart,send_event={id:0l,top:0l,handler:0l,select:1},/set_button
end

pro gsfit_update_queue,state
  widget_control,state.wTab,set_tab_current=1
  for i=0,state.fittasks.Count()-1 do begin
    item=state.fittasks(i)
    line={tim_idx:long(item.t),npix:n_elements(item.idx),status:item.status}
    rows=i eq 0?line:[rows,line]
    ids=i eq 0 ? string(item.id,format='(g0)'):[ids, string(item.id,format='(g0)')]
  endfor
  widget_control,state.wQueue,table_ysize=n_elements(rows)
  if n_elements(ids) gt 0 then widget_control,state.wQueue,set_value=rows,row_labels=[ids]
end

function gsfit_where_pending,state,count
  l=state.fittasks
  pending=l.map(Lambda(l:strupcase(l.status) eq 'PENDING'))
  if pending.IsEmpty() then begin
    count=0
    return,-1
  endif
  pending=where(pending.toarray(),count)
  return,pending
end

pro gsfit_start,state
  if state.fittasks.IsEmpty() then begin
    message,'No tasks in queue, nothing to be done!',/info
    return
  endif
  pending=gsfit_where_pending(state,task_count)
  if task_count eq 0 then begin
    message,'No pending tasks in queue, nothing to be done!',/info
    return
  endif
  allbridges=state.bridges->Get(/all,count=count)
  for i=0, count-1 do begin
    code=allbridges[i]->Status(error=error)
    if code ne 1 then bridges=n_elements(bridges) eq 0?allbridges[i]:[bridges,allbridges[i]]
  end
  bridge_count=n_elements(bridges)
  if bridge_count eq 0 then begin
    message,'All bridges are busy, tasks will be waiting in queue!',/info
    return
  endif
  for i=0,min([bridge_count,task_count])-1 do begin
    task=state.fittasks(pending[i])
    gsfit_sendfittask,bridges[i],state,task
  endfor
end


pro gsfit_readframe, bridge,state,task
  spec_in=bridge->GetVar('spec_in')
  spec_out=bridge->GetVar('spec_out')
  aparms=bridge->GetVar('aparms')
  eparms=bridge->GetVar('eparms')
  time_idx=task.t
  data_size=size((*state.pmaps).data)
  xy=array_indices(data_size[1:2],task.idx,/dim)
  x=xy[0,*]
  y=xy[1,*]
  data_spectrum=(errdata_spectrum=(fit_spectrum=fltarr(n_elements(state.header.freq),n_elements(state.header.pol)<2)))
  sz=size(aparms)
  npix=sz[1]
  nparms=sz[2]
  
    for j=0,npix-1 do begin
      data_spectrum[*]=0
      errdata_spectrum[*]=0
      fit_spectrum[*]=0
      if n_elements(state.header.pol) ne 1 then begin
        data_spectrum[task.fmin:task.fmax,*]=spec_in[j,*,0:1]
        errdata_spectrum[task.fmin:task.fmax,*]=spec_in[j,*,2:3]
        fit_spectrum[task.fmin:task.fmax,*]=spec_out[j,*,0:1]
      endif else begin
        data_spectrum[task.fmin:task.fmax]=spec_in[j,*,0]+spec_in[j,*,1]
        errdata_spectrum[task.fmin:task.fmax]=spec_in[j,*,2]+spec_in[j,*,3]
        fit_spectrum[task.fmin:task.fmax]=spec_out[j,*,0]+spec_out[j,*,1]
      endelse
      afit={x:x[j],y:y[j],t:time_idx,fmin:fix(task.fmin),fmax:fix(task.fmax),data:data_spectrum,errdata:errdata_spectrum, specfit:fit_spectrum}
      for k=0,nparms-1 do begin
        afit=create_struct(afit,state.header.parnames[k],aparms[j,k],state.header.errparnames[k],eparms[j,k])
      endfor
      l=state.fit
      if ~l.IsEmpty() then begin
        filter=(l.Filter(Lambda(l,x,y,t:l.x eq x and l.y eq y and l.t eq t),x[j],y[j],time_idx))
        match=l.where(filter.toarray(),count=count)
        if count gt 0 then begin
          for k=0, count-1 do begin
            if  afit.CHISQR lt l[match[k]].CHISQR or ~state.replace_if_better or (l[match[k]].CHISQR eq 0 and afit.CHISQR gt 0)then begin
               (state.fit).remove,match[k]
               state.fit.Add,afit 
               comp=l[match[k]].CHISQR eq afit.CHISQR?'=':(l[match[k]].CHISQR gt afit.CHISQR?'<':'>')
               message,string(afit.CHISQR,comp,l[match[k]].CHISQR,x[j],y[j],time_idx,format="('New CHISQR=',g0,a0,g0,', replacement made @[x=',g0,', y=',g0,', t=',g0,']!')"),/info 
            endif else begin
              comp=l[match[k]].CHISQR eq afit.CHISQR?'=':'>'
              message,string(afit.CHISQR,comp,l[match[k]].CHISQR,x[j],y[j],time_idx,format="('New CHISQR=',g0,a0,g0,', no replacement made @[x=',g0,', y=',g0,', t=',g0,']!')"),/info
            endelse
          endfor
        endif else state.fit.Add,afit
      endif else state.fit.Add,afit
      widget_control,state.wsavefitlist,set_uvalue=1
    endfor
end

pro gsfit_sendfittask,bridge,state,task
  wait,0.1
  if ~ptr_valid(state.pmaps) then return
  time_idx=task.t
  data_size=size((*state.pmaps).data)
  ij=array_indices(data_size[1:2],task.idx,/dim)
  npix=n_elements(task.idx)
  freq=double(state.header.freq[task.fmin:task.fmax])
  nfreq=n_elements(freq)
  npol=n_elements(state.header.pol)
  dx=((*state.pmaps).dx)[0]
  dy=((*state.pmaps).dy)[0]


  ;===========Define arrays for fitting. First - model, second -EOVSA

  spec_in=dblarr(npix,nfreq,4)
  spec_out=dblarr(npix,nfreq,2)
  
  widget_control,state.lib.wNinput,get_value=ninput
  idx=where(STRCOMPRESS(STRUPCASE(state.header.info.nparms.name),/REM) eq 'NPIX',count)
  if count then ninput[idx]=npix
  idx=where(STRCOMPRESS(STRUPCASE(state.header.info.nparms.name),/REM) eq 'NFREQ',count)
  if count then ninput[idx]=nfreq
  idx=where(STRCOMPRESS(STRUPCASE(state.header.info.nparms.name),/REM) eq 'NFREQ',count)
  if count then ninput[idx]=nfreq
  idx=where(STRCOMPRESS(STRUPCASE(state.header.info.nparms.name),/REM) eq 'STOKESDATA',count)
  if count then ninput[idx]=nfreq
  ninput[idx]=(npol eq 1)?1:2
  widget_control,state.lib.wNinput,set_value=ninput
  widget_control,state.lib.wRinput,get_value=rinput
  idx=where(STRCOMPRESS(STRUPCASE(state.header.info.rparms.name),/REM) eq 'PIXELAREA',count)
  rinput[idx]=dx*dy
  widget_control,state.lib.wRinput,set_value=rinput
  widget_control,state.lib.wRMS,get_value=rmsweight
  widget_control,state.lib.wGuessParms,get_value=GuessParms
  widget_control,state.lib.wMinParms,get_value=MinParms
  widget_control,state.lib.wMaxParms,get_value=MaxParms
  ParGuess=[[temporary(GuessParms)],[temporary(MinParms)],[temporary(MaxParms)]]
  aparms=(eparms=dblarr(npix, n_elements(state.header.info.parms_out)))
  
  sz_data=size((*state.pmaps).data)
  sz_rms=size((*state.pmaps).rms)
  has_rms_map=sz_rms[0] eq sz_data[0]

  flux_roi=reform((*state.pmaps)[task.fmin:task.fmax,*,task.t].data[ij[0,*],ij[1,*]],npix,nfreq,npol)
  err=has_rms_map?reform((*state.pmaps)[task.fmin:task.fmax,*,task.t].rms[ij[0,*],ij[1,*]],npix,nfreq,npol)$
      :reform(((*state.pmaps).rms)[task.fmin:task.fmax,*,task.t],nfreq,npol)
  if npol eq 1 then begin
    FOR i = 0, npix-1 DO BEGIN
      spec_in[i,*,0]=flux_roi[i,*,0]>0; only I STOKES fluxes
      spec_in[i,*,2]=has_rms_map?err[i,*,0]+rmsweight*median(err[i,*,*])/freq $
                     :err[*,0]+rmsweight*median(err)/freq; only I STOKES errors
      ;the second term attempts to account for the frequency-dependent spatial resolution
    ENDFOR
  endif else begin
    FOR i = 0, npix-1 DO BEGIN
      spec_in[i,*,0]=flux_roi[i,*,0]>0
      spec_in[i,*,2]=has_rms_map?err[i,*,0]+rmsweight*median(err[i,*,0])/freq $
                    :err[*,0]+rmsweight*median(err[*,0])/freq
      spec_in[i,*,1]=flux_roi[i,*,1]>0
      spec_in[i,*,3]=has_rms_map? err[i,*,1]+rmsweight*median(err[i,*,1])/freq $
                    :err[*,1]+rmsweight*median(err[*,1])/freq
    ENDFOR  
  endelse

  

  ;===========End array definition============================================================

  ;==========Transfer to the bridge the arrays required for fitting==========

  
  bridge->SetVar,'start_time',systime(/seconds)
  bridge->SetVar,'task_id',task.id
  bridge->SetVar,'ninput',ninput
  bridge->SetVar,'rinput',rinput
  bridge->SetVar,'parguess',parguess
  bridge->SetVar,'freq',double(freq)
  bridge->SetVar,'spec_in',spec_in
  bridge->SetVar,'spec_out',spec_out
  bridge->SetVar,'aparms',aparms
  bridge->SetVar,'eparms',eparms
  bridge->SetVar,'libname',state.header.info.path
  id=bridge->GetVar('id')
  
  bridge->Execute,"res=call_external(libname, "+"'"+state.header.info.get_function[1]+"'"+",ninput,rinput,parguess,freq,spec_in,aparms,eparms,spec_out, /d_value,/unload)",/nowait
  
  ;;==========update the queue;==========
  task.status=string(id,format="('Active on bridge #',g0)")
  state.fittasks(task.id)=task
  gsfit_update_queue,state
end

pro gsfit_callback,status,error,bridge,userdata
  task_id=bridge->GetVar('task_id')
  start_time=bridge->GetVar('start_time')
  duration=systime(/seconds)-start_time
  widget_control,widget_info(userdata,Find_By_Uname='STATEBASE'),get_uvalue=state
  if state.fittasks->IsEmpty() then return

  task=state.fittasks(task_id)
  if task_id ne task.id then message,'WARNING! Task ID mismatch- Data may be corrupted!!!', /info
  if status eq 4 then begin
    task.status=string(duration,format="('Aborted after ', g0, ' seconds')")
    state.fittasks(task.id)=task
    gsfit_update_queue,state
    abort=1
  endif else  begin
    gsfit_readframe, bridge, state, task
    task.status=string(duration,format="('Completed in ', g0, ' seconds')")
    state.fittasks(task.id)=task
    gsfit_update_queue,state
  endelse
  widget_control,state.wfitpix,sensitive=1,set_slider_max=n_elements(state.fit)
  widget_control,state.wfitpix,set_value=n_elements(state.fit)
  widget_control,state.wfitpix,send_event={id:0l,top:0l,handler:0l,value:n_elements(state.fit),drag:0}
  pending=gsfit_where_pending(state,task_count)
  if task_count gt 0 and ~keyword_set(abort) then begin
   task=state.fittasks(pending[0])
   gsfit_sendfittask,bridge,state,task
  endif else begin
    bridges=state.bridges->Get(/all,count=count)
    active=0
    for i=0,count-1 do begin
      code=bridges[i]->Status(error=error)
      case code of
        0:status='Idle'
        1:begin
          status='Active'
          active=1
        end
        2:status='Completed'
        3:status='Error'
        4:status='Aborted'
        else:status='Unknown'
      endcase
      message, 'Bridge #'+string(i)+' status: '+ status,/info
    end
  endelse
end

pro gsfit_abort,state
  bridges=state.bridges->Get(/all,count=count)
  for i=0,count-1 do begin
    code=bridges[i]->Status(error=error)
    if code eq 1 then bridges[i]->Abort
  end
end



pro gsfit_event,event
  widget_control,widget_info(event.top,Find_By_Uname='STATEBASE'),get_uvalue=state
  subdirectory=['resource', 'bitmaps']
  IF TAG_NAMES(event, /STRUCTURE_NAME) EQ 'WIDGET_KILL_REQUEST' THEN BEGIN
    answer=dialog_message(/question,'Do you want to quit GSFIT?')
    if strupcase(answer) eq 'YES' then begin
      widget_control,state.wsavefitlist,get_uvalue=fits2save
      if fits2save then begin
        answ=dialog_message('The current fit list has unsaved changes, do you want to save the list before deleting it from memory?',/question)
        case strupcase(answ) of
          'YES': begin
            file=dialog_pickfile(filter='*.sav',title='Select a filename to save the current fit list',/write,/overwrite)
            if file ne '' then begin
              fit=state.fit.toarray()
              multi_save,lun,fit,file=file,header=state.header,/new,/close
              widget_control,state.wsavefitlist,set_uvalue=0
            endif
          end
          'NO': widget_control,state.wsavefitlist,set_uvalue=0
          else:
        endcase
      endif
      widget_control,state.wsavefitlist,get_uvalue=fits2save
      if ~fits2save then begin
        ptr_free,state.pmaps
        gsfit_abort,state
        bridges=state.bridges->Get(/all,count=count)
        if obj_valid(bridges) then obj_destroy,bridges
        info=state.header.info
        save,info,file='libinfo.inp'
        widget_control,event.top,/destroy
      end
      return
    end
  END  
  IF TAG_NAMES(event, /STRUCTURE_NAME) EQ 'WIDGET_DRAW' THEN BEGIN
   if ptr_valid(state.pmaps)  then begin
        widget_control,event.id,get_value=win_ppd,get_uvalue=g
        wset,win_ppd
        !x=g.x
        !y=g.y
        !z=g.z
        !p=g.p
        widget_control,state.wx,get_uvalue=xpix
        widget_control,state.wy,get_uvalue=ypix
       case event.type of
        0: begin
        ;MouseDown
        cursor,x,y,/nowait,/data
        mindx=min(abs(xpix-x),imin)
        x=xpix[imin]
        mindy=min(abs(ypix-y),jmin)
        y=ypix[jmin]
        case event.press of
          1:begin
            device,set_graphics_function=6
            state.ppd_dev_xrange=[event.x,event.x]
            state.ppd_dev_yrange=[event.y,event.y]
            case 1 of
              state.cursor_on: begin
                state.ppd_data_xrange=[x,x]
                state.ppd_data_yrange=[y,y]
              end
              else: begin
                if (state.proi_on eq 0) or  (state.left_button_down eq 0) then begin
                  state.xroi->Remove,/all
                  state.yroi->Remove,/all
                end
                state.xroi->Add,x
                state.yroi->Add,y
              end
            endcase
            if (state.proi_on eq 1)  then begin
              plots, [state.xroi(state.xroi->Count()-2),x],[state.yroi(state.yroi->Count()-2),y],color=255
            endif
            state.left_button_down=1
          end
          4:begin
            if (state.proi_on eq 0) then begin
              widget_control,state.wx,get_uvalue=xpix
              widget_control,state.wy,get_uvalue=ypix
              mindeltax=min(abs(xpix-x),cx)
              widget_control,state.wx,set_value=cx
              mindeltay=min(abs(ypix-y),cy)
              widget_control,state.wy,set_value=cy
              draw=1
            endif else begin
              state.left_button_down=0
              if state.xroi->Count() ge 2 then begin
                state.xroi->Add,x
                state.yroi->Add,y
                state.xroi->Add,(state.xroi)(0)
                state.yroi->Add,(state.yroi)(0)
              endif else begin
                state.xroi->Remove,/all
                state.yroi->Remove,/all
              endelse
              draw=1
            endelse
          end
          else:
        endcase
      end
      
      1:begin
        ;Mouse Up
        if event.release eq 1 then begin
          cursor,x,y,/nowait,/data
          mindx=min(abs(xpix-x),imin)
          x=xpix[imin]
          mindy=min(abs(ypix-y),jmin)
          y=ypix[jmin]
          state.left_button_down=state.proi_on
          state.ppd_dev_xrange[1]=event.x
          state.ppd_dev_yrange[1]=event.y
          state.ppd_dev_xrange=state.ppd_dev_xrange[sort(state.ppd_dev_xrange)]
          x0= state.ppd_dev_xrange[0]
          x1= state.ppd_dev_xrange[1]
          y0= state.ppd_dev_yrange[0]
          y1= state.ppd_dev_yrange[1]
          if ~state.proi_on then plots,/dev,[x0,x0,x1,x1,x0],[y0,y1,y1,y0,y0]   ; Erase current box
          case 1 of
            state.cursor_on: begin
              state.ppd_data_xrange[1]=x
              state.ppd_data_yrange[1]=y
              state.ppd_data_yrange=state.ppd_data_yrange[sort(state.ppd_data_yrange)]
              draw=1
            end
            state.rroi_on: begin
              x0=(state.xroi->Remove(/all))[0]
              y0=(state.yroi->Remove(/all))[0]
              x1=x
              y1=y
              if (x1 ne x0) AND (y1 NE y0) then begin
                x_list=[x0,x0,x1,x1,x0]
                y_list=[y0,y1,y1,y0,y0]
                state.xroi->Add,x_list,/extract
                state.yroi->Add,y_list,/extract
              endif else begin
                state.xroi->Remove,/all
                state.yroi->Remove,/all
              endelse
              draw=1
            end
            state.froi_on : begin
              if state.xroi->Count() ge 2 then begin
                state.xroi->Add,x
                state.yroi->Add,y
                state.xroi->Add,(state.xroi)(0)
                state.yroi->Add,(state.yroi)(0)
              endif else begin
                state.xroi->Remove,/all
                state.yroi->Remove,/all
              endelse
              device,set_graphics_function=3
              draw=1
            end
            else:     begin
              state.ppd_dev_xrange[0]=event.x
              state.ppd_dev_yrange[0]=event.y
            end
          endcase
          if state.froi_on eq 0 then device,set_graphics_function=3
        end
      end
      
      2: begin
        ;MouseMove
        cursor,data_x,data_y,/nowait,/data
        mindx=min(abs(xpix-data_x),imin)
        data_x=xpix[imin]
        mindy=min(abs(ypix-data_y),jmin)
        data_y=ypix[jmin]
        if state.left_button_down eq 1 then begin
          x0= state.ppd_dev_xrange[0]
          x1= state.ppd_dev_xrange[1]
          y0= state.ppd_dev_yrange[0]
          y1= state.ppd_dev_yrange[1]
          state.ppd_dev_xrange[1]=(x=event.x)
          state.ppd_dev_yrange[1]=(y=event.y)
          case 1 of
            state.froi_on: begin
              plots,/dev,[x1,x],[y1,y],thick=2
              state.xroi->Add,data_x
              state.yroi->Add,data_y
            end
            state.proi_on: begin
              ;                                      plots,/dev,[x0,x1],[y0,y1]   ; Erase current box
              ;                                      plots,/dev,[x0,x],[y0,y]       ; Draw new box
            end
            else: begin
              plots,/dev,[x0,x0,x1,x1,x0],[y0,y1,y1,y0,y0]   ; Erase current box
              plots,/dev,[x0,x0,x,x,x0],[y0,y,y,y0,y0]       ; Draw new box
            end
          endcase
        end
      end
      else:
     endcase
   end
  ENDIF 
  case event.id of
   state.wMouse.Cursor: begin
                          state.cursor_on=event.select
                          widget_control,event.id,set_value=gx_bitmap(filepath(event.select?'scale_active.bmp':'scale.bmp', subdirectory=subdirectory))
                        end
   state.wMouse.RROI: begin
                          state.rroi_on=event.select
                          widget_control,event.id,set_value=gx_bitmap(filepath(event.select?'rectangl_active.bmp':'rectangl.bmp', subdirectory=subdirectory))
                       end
   state.wMouse.FROI: begin
                          state.froi_on=event.select
                          widget_control,event.id,set_value=gx_bitmap(filepath(event.select?'freepoly_active.bmp':'freepoly.bmp', subdirectory=subdirectory))
                      end  
   state.wMouse.PROI: begin
                          state.proi_on=event.select
                          widget_control,event.id,set_value=gx_bitmap(filepath(event.select?'segpoly_active.bmp':'segpoly.bmp', subdirectory=subdirectory))
                       end           
   state.wtime:begin 
                time=state.header.time
                if n_elements(time) gt event.value then time=time[event.value]
                widget_control,state.wtimelabel,set_value=time+strcompress(string(event.value,format="('[',i3,']')"),/rem)
                draw=1
               end 
   state.wfreq:begin 
                freq=state.header.freq
                if n_elements(freq) gt event.value then freq=string(freq[event.value],format="(f5.2,' GHz')")
                widget_control,state.wfreqlabel,set_value=freq+strcompress(string(event.value,format="('[',i3,']')"),/rem)
                draw=1
              end
   state.wpol:draw=1
   state.wx:begin 
             draw=1
            end 
   state.wy:begin
             draw=1
            end 
   state.wpalette: begin
                     tvlct,rgb0,/get
                     widget_control,event.id,get_uvalue=rgb
                     tvlct,rgb
                     gsfit_choose_colortable,rgb,current=state.ctname
                     tvlct,rgb,/get
                     widget_control,event.id,set_uvalue=rgb
                     tvlct,rgb0
                     draw=1
                   end  
   state.wimport: begin
                   ;added capability to directly import a sequence of EOVSA fits files
                   maps=gsfit_readfits(files,flux_threshold=flux_threshold,rms_mask=rms_mask,/sfu)
                   if valid_map(maps) then begin
                    break_file, files[0], disk_log, file
                    goto, validmaps
                   endif
                  end                 
   state.wopen: begin
                 widget_control,state.wsavefitlist,get_uvalue=fits2save
                 if fits2save then begin
                   answ=dialog_message('The current fit list has unsaved changes, do you want to save the list before deleting it from memory?',/question)
                   case strupcase(answ) of
                     'YES': begin
                       file=dialog_pickfile(filter='*.sav',title='Select a filename to save the current fit list',/write,/overwrite)
                       if file ne '' then begin
                         fit=state.fit.toarray()
                         multi_save,lun,fit,file=file,header=state.header,/new,/close
                         widget_control,state.wsavefitlist,set_uvalue=0
                       endif
                     end
                     'NO': widget_control,state.wsavefitlist,set_uvalue=0
                     else:
                   endcase
                 endif
                 widget_control,state.wsavefitlist,get_uvalue=fits2save
                 state.fittasks->Remove,/all
                 state.fit->Remove,/all
                 gsfit_update_queue,state
                 widget_control,state.wfitpix,sensitive=1,set_slider_max=n_elements(state.fit)
                 widget_control,state.wfitpix,set_value=n_elements(state.fit)
                 widget_control,state.wfitpix,send_event={id:0l,top:0l,handler:0l,value:n_elements(state.fit),drag:0}
                 file=dialog_pickfile(filter='*.sav',title='Select an IDL sav file containg an EOVSA map cube structure',/read)
                 if file ne '' then begin
                  maps=eovsa_maps2gsfit(file,/sfu)
                  if valid_map(maps) then begin
                      validmaps:
                      sz=size(maps.data)
                      nx=sz[1]
                      ny=sz[2]
                      sz=size(maps)
                      nfreq=sz[1]
                      maxfreq=nfreq-1
                      npol=sz[2]
                      maxpol=npol-1
                      ntimes=sz[3]
                      maxtime=ntimes-1
                      dx=(maps.dx)[0]
                      dy=(maps.dy)[0]
                      freq=reform(maps[*,0,0].freq)
                      pol=reform(maps[0,*,0].stokes)
                      time=reform(maps[0,0,*].time)
                      ptr_free,state.pmaps
                      state.pmaps=ptr_new(temporary(maps)) 
                      refmap=(*state.pmaps)[0,0]    
                      header=state.header
                      header=rep_tag_value(header,freq,'freq')
                      header=rep_tag_value(header,pol,'pol')
                      header=rep_tag_value(header,time,'time')
                      header=rep_tag_value(header,(*state.pmaps)[0,0],'refmap')
                      state=rep_tag_value(state,header,'header')                 
                      xrange=get_map_xrange((*state.pmaps)[0])
                      xpix=xrange[0]+findgen(nx)*dx
                      yrange=get_map_yrange((*state.pmaps)[0])
                      ypix=yrange[0]+findgen(ny)*dy
                      yrange=get_map_xrange((*state.pmaps)[0])
                      freq=state.header.freq
                      flabels=string(freq[0],format="(f5.2,' GHz')")
                      for i=1,n_elements(freq)-1 do begin
                        flabels=[flabels,string(freq[i],format="(f5.2,' GHz')")]
                      endfor
                      widget_control,state.wMinFreq,set_value=flabels
                      widget_control,state.wMaxFreq,set_value=flabels,SET_DROPLIST_SELECT=maxfreq
                      
                      stokes=reform((*state.pmaps)[0,*,0].stokes)
                      widget_control,state.wpol,set_value=n_elements(stokes) eq 1 ?stokes:['I',stokes],sensitive=(n_elements(stokes) gt 1)
                      widget_control,state.lib.wNinput,get_value=ninput
                      nfreq_idx=where(strcompress(strupcase(state.header.info.nparms.name),/rem) eq 'NFREQ',count)
                      if count ne 0 then ninput[nfreq_idx]=n_elements(freq)
                      mode_idx=where(strcompress(strupcase(state.header.info.nparms.name),/rem) eq 'FITTINGMODE',count)
                      if count ne 0 then ninput[mode_idx]=n_elements(n_elements(stokes))
                      stokes_idx=where(strcompress(strupcase(state.header.info.nparms.name),/rem) eq 'STOKESDATA',count)
                      if count ne 0 then ninput[stokes_idx]=n_elements(n_elements(stokes))

                      widget_control,state.lib.wNinput,set_value=ninput
                      
                      widget_control,state.wfreq, set_slider_max=maxfreq,set_value=0,sensitive=1
                      widget_control,state.wtime, set_slider_max=maxtime,set_value=0,sensitive=1
                      widget_control,state.wx,set_value=0,set_slider_max=nx,set_uvalue=xpix,sensitive=1
                      widget_control,state.wy,set_value=0,set_slider_max=ny,set_uvalue=ypix,sensitive=1
                      widget_control,state.wspectrum.fixed,sensitive=1
                      state.lock=1
                      state.datafile=file
                      widget_control,state.main_base,base_set_title='GSFIT ['+file+']'
                      draw=1
                     endif
                 endif             
                end
                
  state.wMinFreq: begin
                    minfreq=widget_info(state.wMinFreq,/droplist_select)
                    maxfreq=widget_info(state.wMaxFreq,/droplist_select)
                    if minfreq gt maxfreq then begin
                      widget_control,state.wMaxFreq,set_droplist_select=minfreq
                      widget_control,state.wMinFreq,set_droplist_select=maxfreq
                    endif
                    widget_control,state.lib.wNinput,get_value=ninput
                    ninput[3]=maxfreq-minfreq+1
                    widget_control,state.lib.wNinput,set_value=ninput
                 end   
  state.wMaxFreq: begin
                    minfreq=widget_info(state.wMinFreq,/droplist_select)
                    maxfreq=widget_info(state.wMaxFreq,/droplist_select)
                    if minfreq gt maxfreq then begin
                     widget_control,state.wMaxFreq,set_droplist_select=minfreq
                     widget_control,state.wMinFreq,set_droplist_select=maxfreq
                    endif
                    widget_control,state.lib.wNinput,get_value=ninput
                    ninput[3]=maxfreq-minfreq+1
                    widget_control,state.lib.wNinput,set_value=ninput
                 end                          
  
  state.wFitRedo:gsfit_refit,state
  
  state.wFitOne:begin
              widget_control,state.wx,get_value=x0
              widget_control,state.wy,get_value=y0
              widget_control,state.wtime,get_value=t0
              minfreq=widget_info(state.wMinFreq,/droplist_select)
              maxfreq=widget_info(state.wMaxFreq,/droplist_select)
              task={x0:x0,y0:y0,t0:t0,nx:1,ny:1,nt:1,dt:1,fmin:minfreq,fmax:maxfreq}
              gsfit_schedule,state,task,/start
             end    
              
  state.wFitRange:begin
                if ptr_valid(state.pmaps) then begin
                sz=size((*state.pmaps).data)
                nx=sz[1]
                ny=sz[2]
                nf=sz[3]
                np=sz[4]
                nt=sz[5]
                widget_control,state.wtime,get_value=t0
                freq=state.header.freq
                flabels=string(freq[0],format="(f5.2,' GHz')")
                for i=1,n_elements(freq)-1 do begin
                  flabels=flabels+'|'+string(freq[i],format="(f5.2,' GHz')")
                endfor
                minfreq=widget_info(state.wMinFreq,/droplist_select)
                maxfreq=widget_info(state.wMaxFreq,/droplist_select)
                
                if state.xroi.Count() gt 1 then begin
                  xroi=state.xroi.ToArray()
                  yroi=state.yroi.ToArray()
                  widget_control,state.wx,get_uvalue=xpix
                  widget_control,state.wy,get_uvalue=ypix
                  idx=polyfillv(floor((xroi-xpix[0])/(xpix[1]-xpix[0])),floor((yroi-ypix[0])/(ypix[1]-ypix[0])),nx,ny)
                  ij=array_indices([nx,ny],idx,/dim)
                  xrange=minmax(ij[0,*])
                  yrange=minmax(ij[1,*])
                  roi_info=strcompress(string([n_elements(idx),xrange,yrange],format="(i10,' ROI pixels inscribed in x_pix=[',g0,'; ',g0,'] y_pix=[',g0,'; ',g0,']')"))
                  desc=[$
                    '0, BASE,, Column, FRAME', $
                    '1, BASE,, Row, FRAME', $
                    '2, LABEL,'+roi_info+', CENTER', $
                    '1, BASE,, Row, FRAME', $
                    '0, INTEGER, 1, LABEL_LEFT= Fit Starts @ T= '+state.header.time[t0]+' for   , WIDTH=6, TAG=nt',$
                    '2, LABEL,time frames, left', $
                    '1, BASE,, Column, FRAME', $
                    '2, INTEGER, 1, LABEL_LEFT= Time Step:, WIDTH=6, TAG=dt',$
                    '1, BASE,, Row, FRAME', $
                    '2, BUTTON, Fit Selected ROI and Time Range|Fit Full Datacube( '+$
                     strcompress(string(nx,ny,nt,format="(g0,'x',g0,'x',g0,'/dt pixels')"))+'), Exclusive, Column,SET_VALUE=0,LABEL_LEFT='', TAG=full', $
                    '1, BASE,, Row, FRAME', $
                    '0, Droplist,'+flabels +',LABEL_LEFT= Min freq. range:,set_value='+string(minfreq)+', TAG=fmin',$
                    '2, Droplist,'+flabels +', LABEL_LEFT= Max freq. range:, set_value='+string(maxfreq)+',TAG=fmax',$
                    '1, BASE,, ROW,Frame', $
                    '2, BUTTON, Enqueue and Wait|Enqueue and Process|Save Task List, Exclusive, Row,SET_VALUE=1,LABEL_LEFT='', TAG=start', $
                    '1, BASE,, ROW,Frame', $
                    '0, BUTTON, OK, QUIT,' $
                    + 'TAG=OK', $
                    '2, BUTTON, Cancel, QUIT']
                    a = CW_FORM(desc, /COLUMN,title='Fit ROI Selection')
                    if a.full then begin
                      idx=findgen(nx*ny)
                      t0=0
                    endif else begin
                      nt=a.nt>1<(nt-t0)
                    end
                    dt=a.dt>1<nt
                    frange=[a.fmin,a.fmax]
                    frange=frange[sort(frange)]
                    task={idx:idx,t0:t0,nt:nt,dt:dt,fmin:frange[0],fmax:frange[1]}
                endif else begin
                  widget_control,state.wxlabel,get_value=x0
                  widget_control,state.wx,get_value=x
                  x0=strmid(x0,9)
                  widget_control,state.wylabel,get_value=y0
                  widget_control,state.wy,get_value=y
                  y0=strmid(y0,9)
                  desc=[$
                   '0, BASE,, Column, FRAME', $
                   '1, BASE,, Row, FRAME', $
                   '0, INTEGER, 1, LABEL_LEFT= Fit Starts @ Cursor X= '+x0+' for , WIDTH=6, TAG=nx',$
                   '2, LABEL, pixels, left', $
                   '1, BASE,, Row, FRAME', $
                   '0, INTEGER, 1, LABEL_LEFT= Fit Starts @ Cursor Y= '+y0+' for , WIDTH=6, TAG=ny',$
                   '2, LABEL, pixels, left', $
                   '1, BASE,, Row, FRAME', $
                   '0, INTEGER, 1, LABEL_LEFT= Fit Starts @ T= '+state.header.time[t0]+' for   , WIDTH=6, TAG=nt',$
                   '2, LABEL,time frames, left', $
                   '1, BASE,, Column, FRAME', $
                   '2, INTEGER, 1, LABEL_LEFT= Time Step:, WIDTH=6, TAG=dt',$
                   '1, BASE,, Column, FRAME', $
                   '2, BUTTON, Fit Selected Rectangle and Time Range|Fit Full Datacube( '+$
                       strcompress(string(nx,ny,nt,format="(g0,'x',g0,'x',g0,'/dt pixels')"))+'), Exclusive, Column,SET_VALUE=0,LABEL_LEFT='', TAG=full', $
                   '1, BASE,, Row, FRAME', $
                   '0, Droplist,'+flabels +',LABEL_LEFT= Min freq. range:,set_value='+string(minfreq)+', TAG=fmin',$
                   '2, Droplist,'+flabels +', LABEL_LEFT= Max freq. range:, set_value='+string(maxfreq)+',TAG=fmax',$
                   '1, BASE,, ROW,Frame', $
                   '2, BUTTON, Enqueue and Wait|Enqueue and Process|Save Task List, Exclusive, Row,SET_VALUE=1,LABEL_LEFT='', TAG=start', $
                   '1, BASE,, ROW,Frame', $
                   '0, BUTTON, OK, QUIT,' $
                   + 'TAG=OK', $
                   '2, BUTTON, Cancel, QUIT']
                   a = CW_FORM(desc, /COLUMN,title='Fit Range Selection')
                   if a.full then begin
                     x0=0
                     y0=0
                     t0=0
                   endif else begin
                     x0=x
                     y0=y
                     ny=a.ny>1<(ny-y)
                     nx=a.nx>1<(nx-x)
                     nt=a.nt>1<(nt-t0)
                     t0=t0
                   end
                   dt=a.dt>1<nt
                   frange=[a.fmin,a.fmax]
                   frange=frange[sort(frange)]
                   task={x0:x0,y0:y0,t0:t0,nx:nx,ny:ny,nt:nt,dt:dt,fmin:frange[0],fmax:frange[1]}
               endelse
               if a.ok then begin
                 widget_control,state.wMinFreq,set_droplist_select=frange[0]
                 widget_control,state.wMaxFreq,set_droplist_select=frange[1]
                 widget_control,state.lib.wNinput,get_value=ninput
                 ninput[3]=frange[1]-frange[0]+1
                 widget_control,state.lib.wNinput,set_value=ninput
                 if a.start eq 2 then begin
                   info=state.header.info
                   cpinput=rep_tag_value(rep_tag_value(info,state.datafile,'datapath'),task,'task')
                   cpfile=dialog_pickfile(title='Select a filename to save a gsfit command prompt input',filter='*.sav',default='*.sav',/write,/overwrite)
                   if cpfile ne '' then save,cpinput,file=cpfile
                 endif else gsfit_schedule,state,task,start=a.start
               end
               end
             end           
  state.wfitpix: begin
                   widget_control, event.id ,get_value=idx
                   if idx gt 0 then begin
                    fit=state.fit(idx-1)
                    widget_control,state.wx,set_value=fit.x
                    widget_control,state.wy,set_value=fit.y
                    widget_control,state.wtime,set_value=fit.t
                    widget_control,state.wtimelabel,set_value=state.header.time[fit.t]+strcompress(string(fit.t,format="('[',i3,']')"),/rem)
                    draw=1
                   end
                  end    
                  
   state.wQueue: begin
                  help,event
                 end                
   state.wSaveFitList:begin
                       if ptr_valid(state.pmaps) and ~state.fit.IsEmpty() then begin
                        file=dialog_pickfile(filter='*.sav',title='Select a filename to save the current fit list',/write,/overwrite)
                        if file ne '' then begin
                         fit=state.fit.toarray()
                         multi_save,lun,fit,file=file,header=state.header,/new,/close
                         widget_control,state.wsavefitlist,set_uvalue=0
                        end
                       end 
                       end   
    state.wList2View:begin
                          if ~state.fit.IsEmpty() then begin
                           fit=state.fit.toarray()
                           maps=gsfit_log2map(fit,header=state.header)
                           gsfitview,maps
                          end 
                       end 
   state.wExportFitList:begin
                         if  ~state.fit.IsEmpty() then begin
                           file=dialog_pickfile(filter='*.sav',title='Select a filename to conveet and save the current fit list as a structure',/write,/overwrite)
                           if file ne '' then begin
                             fit=state.fit.toarray()
                             maps=gsfit_log2map(fit,header=state.header)
                             save,maps,file=file
                           end  
                         end
                       end                                       
   state.wRestoreFitList:begin
                         if ~ptr_valid(state.pmaps) then begin
                          answ=dialog_message('There is no EOVSA map cube in memory, upload one first!',/error)
                          goto,skip_import
                         endif
                         if ~state.fit.IsEmpty() then begin
                          answ=dialog_message('A not empty fit list already exists in memory, do you want to overwrite it?',/question)
                          if strupcase(answ) ne 'YES' then goto,skip_import
                         endif
                         file=dialog_pickfile(filter=['*.log','*.sav'],title='Select a filename to restore a fit list',/read)
                         if file ne '' then begin
                           fit=gsfit_log2list(file,header=header)
                           if n_elements(fit) eq 0 then begin
                            answ=dialog_message('This file does not have the expected content. Operation aborted!',/error)
                            goto,skip_import
                           endif
                           curr_time=state.header.time
                           curr_freq=state.header.freq     
                           if ~(array_equal(header.time,curr_time) and array_equal(header.freq,curr_freq) ) then begin ;and ~array_equal(header.refmap.data,(*state.pmaps)[0,0].data)
                             answ=dialog_message('This file contains a fit structure not compatible with the EOVSA map cube in memory. Operation aborted!',/error)
                             goto,skip_import
                           endif
                           
                           localinfo=gsfit_libinfo()
                           localinfo.nparms=header.info.nparms
                           localinfo.rparms=header.info.rparms
                           localinfo.parms_in=header.info.parms_in
                           header=rem_tag(header,'info')
                           header=add_tag(header,localinfo,'info')
                           state=rem_tag(state,'header')
                           state=add_tag(state,header,'header')
                           state.fit.remove,/all
                           state.fit.add,fit,/extract
                           widget_control,state.wfitpix,sensitive=1,set_slider_max=n_elements(state.fit) 
                           widget_control,state.wfitpix,set_value=n_elements(state.fit) 
                           info=header.info
                           goto,newinfo
                         end
                         skip_import:
                       end  
   
   state.wSelectTarget: begin
                          libpath=gsfit_select_lib()
                          if file_exist(libpath) then begin
                            widget_control,state.lib.wLibPath, get_value=oldpath
                            if libpath ne oldpath then begin
                              info=gsfit_libinfo(libpath)
                              if n_elements(info) eq 0 then begin
                                answ=dialog_message('Restoring the GSFIT settings from the GSFIT library failed!')
                                return
                              endif
                              newinfo:
                                if tag_exist(state.header,'freq') then freq=state.header.freq
                                if tag_exist(state.header,'time') then time=state.header.time
                                if tag_exist(state.header,'pol') then pol=state.header.pol
                                if tag_exist(state.header,'refmap') then refmap=state.header.refmap
                                header=gsfit_info2header(info,freq=freq,pol=pol,time=time,refmap=refmap)
                                state=rep_tag_value(state,header,'header')
                                wInputBase=widget_info(event.top,find_by_uname='InputBase')
                                gsfit_create_input_widgets,wInputBase,info,input_widgets=input_widgets
                                widget_control,state.lib.wLibPath, set_value=info.path
                                state=rep_tag_value(state,create_struct(input_widgets,'wLibPath',state.lib.wLibPath),'lib')
                             end
                          endif
                        end   
   state.wAbort:begin
                   desc = [ $
                           '1, BASE,, ROW, FRAME', $
                           '2, BUTTON, Abort all active tasks|Delete all pending tasks|Abort all active tasks and flush the queue|Delete all fits and flush the queue!!! , EXCLUSIVE,LABEL_TOP=Select with caution!,' $
                           + 'COLUMN,Set_Value=0,TAG=select', $
                           '1, BASE,, ROW', $
                           '0, BUTTON, OK, QUIT,' $
                           + 'TAG=OK', $
                           '2, BUTTON, Cancel, QUIT']
                           a = CW_FORM(desc, /COLUMN,title='Delete Options')
                           if a.ok then begin
                            case a.select of
                              0: gsfit_abort,state 
                              1: begin
                                  l=state.fittasks
                                  pending=l.map(Lambda(l:strupcase(l.status) eq 'PENDING'))
                                  if ~pending.IsEmpty() then begin
                                    pending=where(pending.toarray(),count)
                                    if count gt 0 then state.fittasks.remove, pending
                                  end
                                  gsfit_update_queue,state
                                 end
                              2:begin 
                                 gsfit_abort,state 
                                 state.fittasks->Remove,/all
                                 gsfit_update_queue,state
                                end 
                              3:begin
                                   gsfit_abort,state 
                                   state.fittasks->Remove,/all
                                   gsfit_update_queue,state
                                   widget_control,state.wsavefitlist,get_uvalue=fits2save
                                   if fits2save then begin
                                    answ=dialog_message('The current fit list has unsaved changes, do you want to save the list before deleting it from memory?',/question)
                                    case strupcase(answ) of
                                    'YES': begin
                                            file=dialog_pickfile(filter='*.sav',title='Select a filename to save the current fit list',/write,/overwrite)
                                            if file ne '' then begin
                                              fit=state.fit.toarray()
                                              multi_save,lun,fit,file=file,header=state.header,/new,/close
                                              widget_control,state.wsavefitlist,set_uvalue=0
                                            endif
                                           end
                                      'NO': widget_control,state.wsavefitlist,set_uvalue=0    
                                      else:   
                                      endcase  
                                   endif    
                                   widget_control,state.wsavefitlist,get_uvalue=fits2save  
                                   if ~fits2save then begin
                                    state.fit->Remove,/all
                                    widget_control,state.wfitpix,sensitive=1,set_slider_max=n_elements(state.fit)
                                    widget_control,state.wfitpix,set_value=n_elements(state.fit)
                                    widget_control,state.wfitpix,send_event={id:0l,top:0l,handler:0l,value:n_elements(state.fit),drag:0}
                                    draw=1
                                   end 
                                 end   
                              else: print,a.select
                            endcase  
                           endif

                 end 
                 
   state.lib.wGuessParms:begin
                          widget_control,event.id,get_value=value
                          state.header.info.parms_in.guess=value
                          draw=1
                         end 
   state.lib.wMinParms:begin
                         widget_control,event.id,get_value=value
                         state.header.info.parms_in.min=value
                       end      
   state.lib.wMaxParms:begin
                         widget_control,event.id,get_value=value
                         state.header.info.parms_in.max=value
                       end         
   state.lib.wrinput:begin
                         widget_control,event.id,get_value=value
                         state.header.info.rparms.value=value
                         draw=1
                       end  
   state.lib.wninput:begin
                         widget_control,event.id,get_value=value
                         if value[5] eq 1 then value[4]=1
                         value[4]=value[4]>1<4
                         widget_control,event.id,set_value=value
                         state.header.info.nparms.value=value
                         draw=1
                       end 
   state.lib.wrms:begin
                         widget_control,event.id,get_value=value
                         state.header.info.rms=value
                         draw=1
                       end                       
   state.wOpenSettings:begin
                        file=dialog_pickfile(filter='*.inp',title='Please select a GSFIT settings file',/read)
                        if file ne '' then begin
                          restore,file
                          if ~(tag_exist(info,'nparms') and tag_exist(info,'rparms')  and tag_exist(info,'parms_out') and tag_exist(info,'parms_in')and tag_exist(info,'path')) then begin
                            answ=dialog_message('Invalid GSFIT settings file!')
                            return
                          endif
                            if tag_exist(state.header,'freq') then freq=state.header.freq
                            if tag_exist(state.header,'time') then time=state.header.time
                            if tag_exist(state.header,'pol') then pol=state.header.pol
                            if tag_exist(state.header,'refmap') then refmap=state.header.refmap
                            header=gsfit_info2header(info,freq=freq,pol=pol,time=time,refmap=refmap)
                            state=rep_tag_value(state,header,'header')
                            wInputBase=widget_info(event.top,find_by_uname='InputBase')
                            gsfit_create_input_widgets,wInputBase,info,input_widgets=input_widgets
                            widget_control,state.lib.wLibPath, set_value=info.path
                            state=rep_tag_value(state,create_struct(input_widgets,'wLibPath',state.lib.wLibPath),'lib')
                            draw=1
                        endif
                       end   
   state.wSaveSettings: begin
                           file=dialog_pickfile(default='inp',filter='*.inp',title='Please select a filename to save the current GSFIT settings',/overwrite,/write)
                           if file ne '' then begin
                             info=state.header.info
                             save,info,file=file
                           endif
                        end                    
   state.wResetSettings:begin
                           answ=dialog_message(['This action will reset the GSFIT settings to their default value!',$
                            'Do you want to save the current settings to a file for later use before proceeding further?'],/question,/cancel )
                           case strupcase(answ) of
                            'YES': begin
                                     file=dialog_pickfile(default='inp',filter='*.inp',title='Please select a filename to save the current GSFIT settings',/overwrite,/write)
                                     if file ne '' then begin
                                       info=state.header.info
                                       save,info,file=file
                                     endif
                                   end
                            'CANCEL':
                            else: begin
                                   info=gsfit_libinfo(state.header.info.path)
                                   if n_elements(info) eq 0 then begin
                                    answ=dialog_message('Restoring the GSFIT settings from the GSFIT library failed!')
                                    return
                                   endif
                                   header=state.header
                                   header=rep_tag_value(header,info,'info')
                                   state=rep_tag_value(state,header,'header')
                                   state.header.info=info
                                   widget_control,state.lib.wNinput, set_value=info.nparms.value
                                   widget_control,state.lib.wRinput, set_value=info.rparms.value
                                   widget_control,state.lib.wGuessParms, set_value=info.parms_in.guess
                                   widget_control,state.lib.wMinParms, set_value=info.parms_in.min
                                   widget_control,state.lib.wMaxParms, set_value=info.parms_in.max
                                   widget_control,state.lib.wLibPath, set_value=info.path
                                   widget_control,state.lib.wrms, set_value=info.rms
                                 end
                           endcase
                       end   
   state.wCopySettings: begin
                         gsfit_fit2guess,state
                         draw=1
                        end                    
   state.wspectrum.fixed:begin
                             widget_control,state.wspectrum.range,sensitive=event.select
                             draw=~event.select
                         end    
   state.wspectrum.range: draw=1  
   state.wspectrum.charsize: draw=1  
   state.wspectrum.threshold: draw=1   
   state.wfastcode_overplot:draw=event.select  
   state.wfastcode_select: begin
                             fastcode_new=gsfit_fastcode(event.str) 
                             if size(fastcode_new,/tname) eq 'STRUCT' then begin
                              draw=1
                              widget_control,event.id,get_uvalue=fastcode_old
                              if size(fastcode_old,/tname) eq 'STRUCT' then begin
                                if tag_exist(fastcode_new,'execute') and tag_exist(fastcode_old,'execute')then begin
                                  if fastcode_new.execute eq fastcode_old.execute then draw=0
                                endif
                              endif
                              widget_control,event.id,set_uvalue=fastcode_new
                             endif
                                                         
                           end                                                                                                                                           
   state.wStart:if event.select then gsfit_start,state   
   state.wnmax: begin
                  widget_control,event.id,get_value=nmax
                  state.nmax=long(nmax)>1
                  widget_control,state.wnmax,set_value=state.nmax
                end
   state.wBridges: begin
                    widget_control,event.id,get_value=nbridges
                    if (state.bridges->Count() eq nbridges) then begin
                      message,'Requested number of bridges matches the number already existing, nothing to be done!',/info
                      goto, exit_bridges
                    endif
                    if (state.bridges->Count() gt nbridges) then begin
                       n=state.bridges->Count()-nbridges
                       message,string(n,format=(n gt 1)?"('Removing ',g0,' bridges')":"('Removing ',g0,' bridge')"),/info
                       for i= nbridges, state.bridges->Count()-1  do begin
                         bridge=state.bridges->Get(position=state.bridges->Count()-1 )
                         state.bridges->Remove,bridge
                         obj_destroy,bridge
                       endfor
                       goto,exit_bridges
                     endif
                     if (state.bridges->Count() lt nbridges) then begin
                       n=nbridges-state.bridges->Count()
                       message,string(n,format=(n gt 1)?"('Adding ',g0,' bridges')":"('Adding ',g0,' bridge')"),/info
                       start_index=state.bridges->Count()
                     endif
                     for i=start_index,nbridges-1 do begin
                      message,strcompress(string(i+1,format="('Initializing bridge #',i3)")),/info
                      bridge=obj_new('IDL_Bridge',userdata=state.main_base,callback='gsfit_callback',out=GETENV('IDL_TMPDIR')+GETENV('USER')+strcompress('gsfit_bridge'+string(i)+'.log',/rem))  
                      if obj_valid(bridge) then begin
                        bridge->SetVar,'id',i
                        code=bridge->Status(error=error)
                        state.bridges->Add,bridge
                        widget_control,state.wBridges,set_value=state.bridges->Count()
                      end
                     end
                     exit_bridges:
                   end 
   state.wMouse.wROISave: begin
                     file=dialog_pickfile(title='Select a filename to save ROI coordinates',filter='*.sav',/overwrite,/write)
                     if file ne '' then begin
                       xroi=state.xroi->ToArray()
                       yroi=state.yroi->ToArray()
                       save,xroi,yroi,file=file
                     endif
                   end  
   
   state.wMouse.wROIopen:begin
                     widget_control,state.wMouse.Cursor,send_event={ID:0L,Top:0l,Handler:0L,SELECT:1L}
                     if widget_info(state.wMouse.RROI,/button) then widget_control,state.wMouse.RROI,send_event={ID:0L,Top:0l,Handler:0L,SELECT:0L}
                     if widget_info(state.wMouse.PROI,/button) then widget_control,state.wMouse.PROI,send_event={ID:0L,Top:0l,Handler:0L,SELECT:0L}
                     if widget_info(state.wMouse.FROI,/button) then widget_control,state.wMouse.FROI,send_event={ID:0L,Top:0l,Handler:0L,SELECT:0L}
                     file=dialog_pickfile(title='Select a filename to restore a set of ROI coordinates',filter='*.sav',/read)
                     if file ne '' then begin
                       restore,file
                       if n_elements(xroi) eq 0 or n_elements(yroi) eq 0 then begin
                         answ=dialog_message('Unexpected file content!')
                       endif else begin
                         state.xroi->Remove,/all
                         state.yroi->Remove,/all
                         state.xroi->Add,xroi,/extract
                         state.yroi->Add,yroi,/extract
                         draw=1
                       endelse
                     endif
                   end 
                                  
   state.wBackground:draw=1                                                                        
   state.wHelp: begin
                 help='http://www.ovsa.njit.edu/wiki/index.php/GSFIT_Help'
                 if !version.os_family eq 'Windows' then spawn,'start /max '+help else answ=dialog_message(' For help, please open ' +help+' in your preffred browser.')    
                end                                      
   else:
  endcase
  widget_control,widget_info(event.top,Find_By_Uname='STATEBASE'),set_uvalue=state
  gsfit_draw,state,draw
end

pro gsfit_create_input_widgets,wInputBase,info,input_widgets=input_widgets
  wInfoBase=widget_info(wInputBase,find_by_uname='InfoBase')
  if widget_valid(wInfoBase) then widget_control,wInfoBase,/destroy
  wInfoBase=widget_base(wInputBase,/column,uname='InfoBase')
  wNRInputBase=widget_base(wInfoBase,/row)
  wNinputBase=widget_base(wNRInputBase,/column)
  wNinput=cw_objarray(wNinputBase,value=info.nparms.value,names=strcompress(info.nparms.name+info.nparms.unit),/frame,inc=1,/static,sensitive=info.nparms.user,/vert,/right,xtextsize=10,font=!defaults.font,type=1l)
  wRMS=cw_objarray(wNInputBase,value=info.rms,names=' RMS weighting',/right,xtextsize=10,/frame,font=!defaults.font,/static)
  wRInputBase=widget_base(wNRInputBase,/column)
  wRinput=cw_objarray(wRInputBase,value=info.rparms.value,names=strcompress(info.rparms.name+info.rparms.unit),/frame,inc=0.1,/static,sensitive=info.rparms.user,/vert,/right,xtextsize=6,font=!defaults.font)


  wPInputBase=widget_base(wInfoBase,/row)
  wGuessBase=widget_base(wPInputBase,/column)
  wGuessLabel=widget_label(wGuessBase,value='Initial Guess Parameters',/align_center,font=!defaults.font)
  wGuessParms=cw_objarray(wGuessBase,value=info.parms_in.guess,names=strcompress(info.parms_in.name+info.parms_in.unit),/frame,inc=0.1,/static,sensitive=info.parms_in.user,display=info.parms_in.user,/vert,/right,xtextsize=10,font=!defaults.font)

  wMinBase=widget_base(wPInputBase,/column)
  wMinLabel=widget_label(wMinBase,value='Minimum bound',/align_center,font=!defaults.font)
  wMinParms=cw_objarray(wMinBase,value=info.parms_in.min,names='',/frame,inc=0.1,/static,sensitive=info.parms_in.user,display=info.parms_in.user,/vert,xtextsize=12,font=!defaults.font)

  wMaxBase=widget_base(wPInputBase,/column)
  wMaxLabel=widget_label(wMaxBase,value='Maximum bound',/align_center,font=!defaults.font)
  wMaxParms=cw_objarray(wMaxBase,value=info.parms_in.max,names='',/frame,inc=0.1,/static,sensitive=info.parms_in.user,display=info.parms_in.user,/vert,xtextsize=13,font=!defaults.font)
  input_widgets={wNInput:wNinput,wRInput:wRInput,wGuessParms:wGuessParms,wMinParms:wMinParms,wMaxParms:wMaxParms,wRMS:wRMS}
end

pro gsfit_list_slider_set_value,id,value
 max_value=max(widget_info(id,/slider_min_max))
 widget_control,widget_info(widget_info(id,/parent),find_by_uname='fitpixlabel'),set_value=(value eq 0)?'No fit solution computed for the selected pixel!':'Selected Fit Solution: '+strcompress(string(value,max_value,format="(i8,'/',i8)"),/rem)
 widget_control,id,pro_set_value=''
 widget_control,id,set_value=value
 widget_control,id,pro_set_value='gsfit_list_slider_set_value'
end

pro gsfit,nthreads
  gsfitdir=file_dirname((ROUTINE_INFO('gsfit',/source)).path,/mark)
  cd,gsfitdir,curr=cdir
    resolve_routine,'oploterr'
    resolve_routine,'gsfit_log2map',/is_function,/no_recompile
    resolve_routine,'gsfit_freqpoltime',/is_function,/no_recompile
    resolve_routine,'gsfit_log2list',/is_function,/no_recompile
    resolve_routine,'gsfitview',/no_recompile
    resolve_routine,'gsfitcp',/no_recompile
    resolve_routine,'gsfit_energy_computation',/no_recompile
    resolve_routine,'load_pyct',/no_recompile
    resolve_routine,'gsfit_pyct_names',/is_function,/no_recompile
    resolve_routine,'gsfit_ct_names',/is_function,/no_recompile
    resolve_routine,'gsfit_loadct',/no_recompile
    resolve_routine,'gsfit_choose_colortable',/no_recompile
    cd,get_logenv('SSW')+'/packages/gx_simulator/util'
    resolve_routine,'gx_plot_label',/no_recompile
    cd,get_logenv('SSW')+'/packages/gx_simulator/support'
    resolve_routine,'tvplot'
  cd,cdir
  if !version.os_family eq 'Windows' then set_plot,'win' else set_plot,'x'
  defsysv,'!DEFAULTS',EXISTS=exists
  if not exists then gx_defparms
  device, get_screen_size=scr
  if !version.os_family eq 'Windows' then begin
    if scr[0] lt 3200 then !defaults.font='lucida console*12' else !defaults.font='lucida console*24'
  endif else begin
    if scr[0] lt 3200 then !defaults.font='' else !defaults.font=''
  endelse
  if scr[0] lt 3200 then nb=16 else nb=32
  subdirectory=['resource', 'bitmaps']
  xsize=scr[1]/2
  ysize=0.8*scr[1]
  main_base= WIDGET_BASE(Title ='GSFIT',/column,UNAME='MAINBASE',/TLB_KILL_REQUEST_EVENTS,TLB_FRAME_ATTR=0,$
  x_scroll_size=3*xsize*1.06,y_scroll_size=ysize,/scroll)
  state_base=widget_base(main_base, /column,UNAME='STATEBASE')
  wToolbarBase=widget_base(state_base, /row,/frame,UNAME='TOOLBAR',/toolbar)
  wImport= WIDGET_BUTTON(wToolbarBase, VALUE=gx_bitmap(filepath('importf.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Import EOVSA Fits Dataset')
  wOpen= WIDGET_BUTTON(wToolbarBase, VALUE=gx_bitmap(filepath('open.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Upload EOVSA Map Cube')
  
  tvlct,rgb0,/get
  gsfit_loadct,'viridis'
  tvlct,rgb,/get
  tvlct,rgb0
   
  wPalette = widget_button( wToolbarBase, $
    value=gx_bitmap(filepath('palette.bmp', subdirectory=subdirectory)), $
    /bitmap,tooltip='Change Color Table', uvalue=rgb)   
    
  wCursorBase=widget_base(wToolbarBase,/exclusive,/row)
  wCursor= WIDGET_BUTTON(wCursorBase, VALUE=gx_bitmap(filepath('scale_active.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Cursor',uname='cursor')
  widget_control,wCursor,set_button=1
  wRROI= WIDGET_BUTTON(wCursorBase, VALUE=gx_bitmap(filepath('rectangl.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Rectangular ROI Selection',uname='rroi')
  wPROI= WIDGET_BUTTON(wCursorBase, VALUE=gx_bitmap(filepath('segpoly.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Polygonal ROI Selection',uname='froi')
  wFROI= WIDGET_BUTTON(wCursorBase, VALUE=gx_bitmap(filepath('roi.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Free-hand ROI Selection',uname='froi')
  wROISave= WIDGET_BUTTON(wToolbarBase, VALUE=gx_bitmap(filepath('export.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Save ROI')
  wROIOpen= WIDGET_BUTTON(wToolbarBase, VALUE=gx_bitmap(filepath('importf.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Import ROI')
  
  wlabel=widget_label(wToolbarBase,value='Fit Frequency Range:',font=!defaults.font)  
  wMinFreq=widget_droplist(wToolbarBase,value=[' 1.00 GHz '])
  wMaxFreq=widget_droplist(wToolbarBase,value=['18.00 GHz'])
  
  wFitOne= WIDGET_BUTTON(wToolbarBase, VALUE=gx_bitmap(filepath('plot.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Fit Selected Pixel')  
  wFitRange= WIDGET_BUTTON(wToolbarBase, VALUE=gx_bitmap(filepath('data_range.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Fit Range')  
  wFitRedo= WIDGET_BUTTON(wToolbarBase, VALUE=gx_bitmap(filepath('redo.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Redo Fits Above CHISQR Thresholds')   
  wStart=widget_button(wToolbarBase,value=gx_bitmap(gx_findfile('play.bmp')),tooltip='Process the task queue',/bitmap,uname='Queue_START')
  wAbort=widget_button(wToolbarBase,value=gx_bitmap(filepath('delete.bmp', subdirectory=subdirectory)),tooltip='Abort or Delete Tasks',/bitmap,uname='Queue_ABORT')
  wSaveFitList= WIDGET_BUTTON(wToolbarBase, VALUE=gx_bitmap(filepath('save.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Save Fit List',uvalue=0)
  wRestoreFitList= WIDGET_BUTTON(wToolbarBase, VALUE=gx_bitmap(filepath('importf.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Restore Fit List')
  wList2View= WIDGET_BUTTON(wToolbarBase, VALUE=gx_bitmap(filepath('view.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Send Fit List to GSFITVIEW')
  wExportFitList= WIDGET_BUTTON(wToolbarBase, VALUE=gx_bitmap(filepath('export.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Export Fit List as a Map Structure',uvalue=0)
  wHelp= WIDGET_BUTTON(wToolbarBase, VALUE=gx_bitmap(filepath('help.bmp', subdirectory=subdirectory)),$
    /bitmap,tooltip='Help')  
  
  display_base=WIDGET_BASE(state_base,/row,UNAME='DISPLAYBASE')
  left_panel=WIDGET_BASE(display_base,/column,UNAME='LEFTPANEL')
  right_panel=WIDGET_BASE(display_base,/column,UNAME='RIGHTPANEL')
  display_panel=WIDGET_BASE(display_base,/column,UNAME='DisplayPANEL')
  wfitpixlabel=widget_label(display_panel,xsize=xsize,font=!defaults.font,uname='fitpixlabel',value='Fit Solution Selector')
  wfitpix=WIDGET_SLIDER(display_panel,xsize=xsize,uvalue='Go To Fit',max=1,font=!defaults.font,uname='fitpix',sensitive=0,/suppress,pro_set_value='gsfit_list_slider_set_value')
    
    wTab=WIDGET_TAB(display_panel,/align_left,font=!defaults.font,uname='Tab')
    
    wInputBase=widget_base(wTab,title='GSFIT SETTINGS',/column,uname='InputBase')  
    wSettingsToolbarBase=widget_base(wInputBase, /row,/frame,UNAME='TOOLBAR',/toolbar)
    wOpenSettings= WIDGET_BUTTON(wSettingsToolbarBase, VALUE=gx_bitmap(filepath('open.bmp', subdirectory=subdirectory)),$
      /bitmap,tooltip='Upload GSFIT Settings')
    wSaveSettings= WIDGET_BUTTON(wSettingsToolbarBase, VALUE=gx_bitmap(filepath('save.bmp', subdirectory=subdirectory)),$
      /bitmap,tooltip='Save Current GSFIT Settings')
    wResetSettings= WIDGET_BUTTON(wSettingsToolbarBase, VALUE=gx_bitmap(filepath('reset.bmp', subdirectory=subdirectory)),$
      /bitmap,tooltip='Restore Default GSFIT Settings')
    wCopySettings= WIDGET_BUTTON(wSettingsToolbarBase, VALUE=gx_bitmap(filepath('copy.bmp', subdirectory=subdirectory)),$
      /bitmap,tooltip='Copy guess parameters from fit')  
    wSelectTarget= WIDGET_BUTTON( wSettingsToolbarBase, VALUE=gx_bitmap(filepath('select.bmp', subdirectory=subdirectory)),$
      /bitmap,tooltip='Select Compiled Fitting Routine')
    info=gsfit_libinfo()
    if size(info,/tname) eq 'UNDEFINED' then info=gsfit_libinfo(/get)
    wLibPath=widget_label( wSettingsToolbarBase,/dynamic,value=info.path[0])    
       
  
    gsfit_create_input_widgets,wInputBase,info,input_widgets=input_widgets
    
    wTaskBase=widget_base(wTab,title='GSFIT Task Queue')
    
    wQueue=widget_table(wTaskBase,font=!defaults.font,ysize=0,xsize=3,$
      y_scroll_size=0,x_scroll_size=0,COLUMN_WIDTHS =[150,150,600],$
      edit=0,format=format,$
      column_labels=['time_idx','#pixels','status'],uname='Queue',$
      scr_ysize=xsize,scr_xsize=xsize,/resizeable_columns)
    widget_control,wQueue,table_ysize=0 
  lleft_panel=widget_base(left_panel,/row)  
 
  freq_base=widget_base(lleft_panel,/column)
  wfreqlabel=widget_label(freq_base,xsize=0.9*xsize,value='Frequency',font=!defaults.font,/align_center,uname='freqlabel')
  wfreq=WIDGET_SLIDER(freq_base,xsize=0.9*xsize,max=maxfreq,uvalue='FREQ',font=!defaults.font,/suppress,uname='frequency',sensitive=0)
  label=WIDGET_LABEL(left_panel,xsize=xsize,font=!defaults.font,value='')
  stokes_base=widget_base(lleft_panel,/column)
  wstokeslabel=widget_label(stokes_base,xsize=0.1*xsize,value='Stokes',font=!defaults.font,/align_center,uname='stokeslabel')
  wpol=widget_droplist(stokes_base,xsize=0.1*xsize,value=['   '],sensitive=0)
  
  rright_panel=widget_base(right_panel,/column)
  wtimelabel=widget_label(rright_panel,xsize=xsize,value='Time',font=!defaults.font,/align_center,uname='timelabel')
  wtime=WIDGET_SLIDER(rright_panel,xsize=xsize,uvalue='TIME',max=maxtime,font=!defaults.font,/suppress,uname='time',sensitive=0)
  label=WIDGET_LABEL(rright_panel,xsize=xsize,font=!defaults.font,value='')
  

   
  wdatamap=WIDGET_DRAW(left_panel,xsize=xsize,ysize=xsize,UNAME='DATAMAP',$
                          /button_events, $
                          /motion_events, $
                          retain=1,$
                          /expose_events, $
                          graphics_level=1 $
                          )                      
  wspecplot=WIDGET_DRAW(right_panel,xsize=xsize,ysize=xsize,UNAME='SPECTRUM',$
                          /expose_events, $
                          retain=1,$
                          graphics_level=1 $
                          )
  wslider_base=widget_base(left_panel,/row)
  wslider_left_base=widget_base(  wslider_base,/column)
  wslider_right_base=widget_base( wslider_base,/column)
  wxlabel=widget_label(wslider_left_base,xsize=xsize/2,value='Cursor X',font=!defaults.font,/align_center,uname='xlabel')
  wx=WIDGET_SLIDER(wslider_left_base,xsize=xsize/2,uvalue='x',max=xsize-1,font=!defaults.font,/suppress,uname='cursor_x',sensitive=0)
  wylabel=widget_label(wslider_right_base,xsize=xsize/2,value='Cursor Y',font=!defaults.font,/align_center,uname='ylabel')
  wy=WIDGET_SLIDER(wslider_right_base,xsize=xsize/2,max=xsize-1,uvalue='y',font=!defaults.font,uname='cursor_y',/suppres,sensitive=0)
  
  woptions_base=widget_base(left_panel,/row,/frame)
  wcharsize=cw_objfield(widget_base(woptions_base,/frame),value=!version.os_family eq 'Windows'?1:1,inc=0.1,min=0.1,max=5,label='Plot Charsize: ',font=!defaults.font,xtextsize=6)
  wapplythreshold=cw_bgroup(widget_base(woptions_base,/frame),['Apply Integrated Flux Threshold'],/nonexclusive,font=!defaults.font)
  woptions_base=widget_base(left_panel,/frame)
  wBackground=cw_bgroup(woptions_base,['White Plot Background', 'Grey Labels Background'],set_value=[0,0],column=2,/nonexclusive,font=!defaults.font)
  
  wyrangelabel=widget_label(right_panel,xsize=xsize,value=' ',font=!defaults.font,/align_center,uname='xlabel')
  wyrangebase=widget_base(right_panel,/row,/frame)
  wyrange=cw_objarray(wyrangebase,value=[0.0,0.0],inc=100,names=['Min Flux: ','Max Flux: '],font=!defaults.font,/static,xtextsize=10)
  widget_control,wyrange,sensitive=0
  wyrangefix=cw_bgroup(widget_base(wyrangebase,/frame),['Fix Y Range'],/nonexclusive,font=!defaults.font)
  widget_control,wyrangefix,sensitive=0 
  wtotalflux=cw_objfield(widget_base(right_panel,/frame),value=0.0,inc=100,label='Bandwith Integrated Flux: ',font=!defaults.font,/indicator,xtextsize=24, units='sfu*GHz')
  fastcode_base=widget_base(right_panel,/frame,/row)
  wfastcode_overplot=cw_bgroup(widget_base(fastcode_base),['No Fast Code Overplot','Guess Solution','Fit Solution'],set_value=0,/exclusive,/row) 
  
  wlabel=widget_label(fastcode_base,value='Fast Code: ')
  isWin=!version.os_family eq 'Windows'
  wfastcode_select=widget_combobox(fastcode_base,value=isWin ?['gs_transfer_dp.pro','mw_transfer_arr.pro']:'mw_transfer_arr.pro',sensitive=isWin)
  widget_control,wfastcode_select,set_uvalue=gsfit_fastcode(widget_info(wfastcode_select,/combobox_gettext))
  
  if isWin then set_plot,'win' else set_plot,'x'                    
  window,/free,/pixmap,xsiz=xsize,ysiz=xsize
  erase,0
  wpixmap=!d.window                        
  WIDGET_CONTROL, /REALIZE, main_base
  default,nx,100l
  default,ny,100l
  default,nfreq,100l
  default,ntimes,100l
  default,pmaps,ptr_new()
  
  if n_elements(nthreads) eq 0 then nthreads=1 else nthreads=nthreads>1
  bridges=obj_new('IDL_Container')
  wBridges= cw_objfield(wToolbarBase,min=1,max=!CPU.HW_NCPU,value=1,label='Number of parallel threads:',xtextsize=3,inc=1,type=1l)
  wNmax= cw_objfield(wToolbarBase,min=1,max=10000,value=400,label='Max pixels per task:',xtextsize=4,inc=1,type=1l)
  for i=0,nthreads-1 do begin
    message,strcompress(string(i+1,format="('Initializing bridge #',i3)")),/info
    bridge=obj_new('IDL_Bridge',userdata=main_base,callback='gsfit_callback',out=GETENV('IDL_TMPDIR')+GETENV('USER')+strcompress('gsfit_bridge'+string(i)+'.log',/rem))  
    if obj_valid(bridge) then begin
      bridge->SetVar,'id',i
      bridges->Add,bridge
      widget_control,wBridges,set_value=bridges->Count()
    end
  end
  
  state=$
    {main_base:main_base,$
    wBridges:wBridges,$
    wnmax:wNmax,$
    nmax:400L,$
    datafile:'',$
    nfreq:nfreq,$
    ntimes:ntimes,$
    lock:0b,$
    pmaps:pmaps,$
    wbase:main_base,$
    wdatamap:wdatamap,$
    wspectrum:{plot:wspecplot,range:wyrange,fixed:wyrangefix,totalflux:wtotalflux,charsize:wcharsize,threshold:wapplythreshold},$
    wfreq:wfreq,$
    wpol:wpol,$
    wx:wx,$
    wy:wy,$
    wtime:wtime,$
    wpixmap:wpixmap,$
    wOpen:wOpen,$
    wImport:wImport,$
    wFitOne:wFitOne,$
    wFitRange:wFitRange,$
    wFitRedo:wFitRedo,$
    wRestoreFitList:wRestoreFitList,$
    wSaveFitList:wSaveFitList,$
    wSelectTarget:wSelectTarget,$
    wExportFitList:wExportFitList,$
    wfreqlabel:wfreqlabel,$
    wtimelabel:wtimelabel,$
    wxlabel:wxlabel,$
    wylabel:wylabel,$
    wPalette:wPalette,$
    ctname:'viridis',$
    fit:list(),$
    wfitpix:wfitpix,$
    whelp:whelp,$
    fittasks:list(),$
    bridges:bridges,$
    wTab:wTab,$
    wList2View: wList2View,$
    wQueue:wQueue,wStart:wStart,wAbort:wAbort,$
    wOpenSettings:wOpenSettings,$
    wSaveSettings:wSaveSettings,$
    wResetSettings:wResetSettings,$
    wCopySettings:wCopySettings,$
    wBackground:wBackground,$
    header:gsfit_info2header(info),$
    wMouse:{Cursor:wCursor,RROI:wRROI,FROI:wFROI,PROI:wPROI,wROISave:wROISave,wROIOpen:wROIOpen},$
    ppd_dev_xrange:[0,0],ppd_dev_yrange:[0,0],$
    ppd_data_xrange:[0.0,0.0],ppd_data_yrange:[0.0,0.0],$
    left_button_down:0, $
    cursor_on:1, $
    froi_on:0, $
    rroi_on:0, $
    proi_on:0, $
    xroi:list(), $
    yroi:list(), $
    wMinFreq:wMinFreq,$
    wMaxFreq:wMaxFreq,$
    wfastcode_overplot:wfastcode_overplot,$
    wfastcode_select:wfastcode_select,$
    replace_if_better:1,$
    lib:create_struct(input_widgets,'wLibPath',wLibPath)}
  widget_control,state_base,set_uvalue=state  
  XMANAGER, 'gsfit', main_base ,/no_block
  GSFIT_draw,state,draw
end