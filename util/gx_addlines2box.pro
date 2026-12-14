function gx_addlines_unswap_xy, data, dim, index=index
  ; The library's first axis is the box's second axis. dim is the box shape.
  nx=dim[0]
  ny=dim[1]
  if keyword_set(index) then begin
    data=long64(data)
    kx=data mod ny
    tmp=data/ny
    ky=tmp mod nx
    kz=tmp/nx
    data=ky+nx*(kx+ny*kz)
  endif
  return,transpose(reform(data,ny,nx,dim[2]),[1,0,2])
end

pro gx_addlines2box, box,tr_height_km, status=status, physLength=physLength, physLToStart=physLToStart, avField=avField, startIdx=startIdx, endIdx=endIdx,lib_path=lib_path,elapsed_time=elapsed_time,_extra = _extra
  t0=systime(/seconds)
  if tag_exist(box,'bx') then begin
    dim=size(box.bx,/dim)
  endif else begin
    if tag_exist(box,'bcube') then begin
      ;this is needed to recompute lines for a box obtained from an already existing gx model because gx_model2box creates a box having a Bcube tag
      bx=box.bcube[*,*,*,0]
      by=box.bcube[*,*,*,1]
      bz=box.bcube[*,*,*,2]
      box=rem_tag(box,'Bcube')
      box=add_tag(box,temporary(bx),'bx',/no_copy,/duplicate)
      box=add_tag(box,temporary(by),'by',/no_copy,/duplicate)
      box=add_tag(box,temporary(bz),'bz',/no_copy,/duplicate)
    endif else message,'Required [Bx,By,Bz] or Bcube tags missing from the provided box argument'
  endelse 
  if not tag_exist(box,'dr') then box=add_tag(box,[1000,1000,1000]/gx_rsun(unit='km'),'dr',/no_copy,/duplicate)
  default,tr_height_km,1000
  chromo_level=tr_height_km
  if n_elements(lib_path) eq 0 then lib_path=gx_libpath('nlfff')
  ; physLToStart is the distance from the line start to each voxel. It describes
  ; that voxel only when the line was traced through the voxel center
  ; (reduce_passed=0, also selected by /center_vox).
  ; The wrapper exchanges x and y before the library call. The library converts
  ; outputs back only when the seed pointer is null, and this call does not
  ; pass one, so status, length, field, and the feet come back on the exchanged
  ; axes. The library conversion also omits the distance cube. Undo the
  ; exchange here for every cube. A seed list is already one value per seed,
  ; so that result is stored as the library returned it.
  unswap=1b
  if size(_extra,/tname) eq 'STRUCT' then if tag_exist(_extra,'inputseeds') then unswap=0b
  rc=gx_box_calculate_lines(lib_path, box, status=status, physLength=physLength, physLToStart=physLToStart, avField=avField, startIdx=startIdx, endIdx=endIdx,chromo_level=chromo_level,_extra=_extra)
  elapsed_time=systime(/seconds)-t0
  message,strcompress(string(elapsed_time,format="('Field line computation performed using DLL implementation in ',g0,' seconds')")),/info
  dim=size(box.bx,/dim)
  keep_l1=n_elements(physLToStart) eq n_elements(physLength)
  if unswap then begin
    status=gx_addlines_unswap_xy(status,dim)
    startidx=gx_addlines_unswap_xy(startidx,dim,/index)
    endidx=gx_addlines_unswap_xy(endidx,dim,/index)
    avField=gx_addlines_unswap_xy(avField,dim)
    physLength=gx_addlines_unswap_xy(physLength,dim)
    if keep_l1 then physLToStart=gx_addlines_unswap_xy(physLToStart,dim)
  endif else begin
    status=reform(status,dim)
    startidx=reform(startidx,dim)
    endidx=reform(endidx,dim)
    avField=reform(avField,dim)
    physLength=reform(physLength,dim)
    if keep_l1 then physLToStart=reform(physLToStart,dim)
  endelse
  gx_sortlines,status,startidx,endidx
  box=rep_tag_value(box,status,'status',/no_copy,/duplicate)
  box=rep_tag_value(box,startidx,'startidx',/no_copy,/duplicate)
  box=rep_tag_value(box,endidx,'endidx',/no_copy,/duplicate)
  box=rep_tag_value(box,avField,'avField',/no_copy,/duplicate)
  box=rep_tag_value(box,physLength,'physLength',/no_copy,/duplicate)
  if keep_l1 then box=rep_tag_value(box,physLToStart,'physLToStart',/no_copy,/duplicate) $
  else if tag_exist(box,'physLToStart') then box=rem_tag(box,'physLToStart')
;  idx=where((status and 4L) eq 4L)
;  oidx=where((status and 16L) eq 16L)
;  bmed=avField[idx]
;  obmed=avField[oidx]
;  length=physlength[idx]
;  olength=physlength[oidx]
;  foot1=startIdx[idx]
;  foot2=endIdx[idx]
;  ofoot1=startIdx[oidx]
;  ofoot2=endIdx[oidx]
;  if n_elements(alpha) ne 0 then box=rep_tag_value(box,alpha,'alpha',/no_copy,/duplicate)
;  if n_elements(curlb) ne 0 then box=rep_tag_value(box,curlb,'curlb',/no_copy,/duplicate)
;  if n_elements(idx) ne 0 then box=rep_tag_value(box,idx,'idx',/no_copy,/duplicate)
;  if n_elements(bmed) ne 0 then box=rep_tag_value(box,bmed,'bmed',/no_copy,/duplicate)
;  if n_elements(length) ne 0 then box=rep_tag_value(box,length,'length',/no_copy,/duplicate)
;  if n_elements(foot1) ne 0 then box=rep_tag_value(box,foot1,'foot1',/no_copy,/duplicate)
;  if n_elements(foot2) ne 0 then box=rep_tag_value(box,foot2,'foot2',/no_copy,/duplicate)
;  if n_elements(oalpha) ne 0 then box=rep_tag_value(box,alpha,'oalpha',/no_copy,/duplicate)
;  if n_elements(ocurlb) ne 0 then box=rep_tag_value(box,curlb,'ocurlb',/no_copy,/duplicate)
;  if n_elements(oidx) ne 0 then box=rep_tag_value(box,oidx,'oidx',/no_copy,/duplicate)
;  if n_elements(obmed) ne 0 then box=rep_tag_value(box,obmed,'obmed',/no_copy,/duplicate)
;  if n_elements(olength) ne 0 then box=rep_tag_value(box,olength,'olength',/no_copy,/duplicate)
;  if n_elements(ofoot1) ne 0 then box=rep_tag_value(box,ofoot1,'ofoot1',/no_copy,/duplicate)
;  if n_elements(ofoot2) ne 0 then box=rep_tag_value(box,ofoot2,'ofoot2',/no_copy,/duplicate)  
  bx=box.bx
  box=rem_tag(box,'bx')
  by=box.by
  box=rem_tag(box,'by')
  bz=box.bz
  box=rem_tag(box,'bz')
  dim=size(bx,/dim)
  bcube=fltarr(dim[0],dim[1],dim[2],3)
  bcube[*,*,*,0]=temporary(bx)
  bcube[*,*,*,1]=temporary(by)
  bcube[*,*,*,2]=temporary(bz)
  box=add_tag(box,temporary(bcube),'bcube',/no_copy,/duplicate)
end