pro gx_compute_coronal_model,tr_height_km,use_idl=use_idl,center_vox=center_vox,_extra=_extra
  default,tr_height_km,1000
  tr_height=tr_height_km/(gx_rsun(unit='km'))
  file=dialog_pickfile(filter=['*.gxm','*.sav'])
  if file eq '' then return
  if keyword_set(use_idl) then $
    message,'The IDL PARTICLE_TRACE coronal tracer has been retired. Field lines are computed with the AMaFiL library.',/info
  break_file, file, disk_log, dir, filnam, ext, fversion, node, /last_dot
  if strupcase(ext) eq '.SAV' then begin
    restore,file
    if keyword_set(center_vox) then gx_addlines2box, box,tr_height_km,reduce_passed=0,_extra=_extra $
    else gx_addlines2box, box,tr_height_km,_extra=_extra
    save,box,file=file
  endif else begin
    model=gx_read(file)
    model->ComputeCoronalModel,tr_height=tr_height,/compute,center_vox=center_vox,_extra=_extra
    save,model,file=file
  endelse
end
