function gx_libpath_select_so,candidates
  ; Pick the platform-appropriate shared library from a file_search list.
  if n_elements(candidates) eq 0 then return,''
  if size(candidates,/type) ne 7 then return,''
  good=where(candidates ne '',ngood)
  if ngood eq 0 then return,''
  candidates=candidates[good]
  if n_elements(candidates) eq 1 then return,candidates[0]
  arm_idx=where(strmatch(candidates,'*arm*',/fold_case) eq 1,arm_count)
  x86_idx=where(strmatch(candidates,'*x86*',/fold_case) eq 1,x86_count)
  linux_idx=where((strmatch(candidates,'*x86*',/fold_case) eq 0) and $
                  (strmatch(candidates,'*arm*',/fold_case) eq 0),linux_count)
  if !version.os eq 'darwin' then begin
    if (!version.arch eq 'x86_64') and (x86_count gt 0) then return,candidates[x86_idx[0]]
    if (!version.arch ne 'x86_64') and (arm_count gt 0) then return,candidates[arm_idx[0]]
    ; Fall back to a generic .so name if no arch-tagged binary exists.
    if linux_count gt 0 then return,candidates[linux_idx[0]]
    return,candidates[0]
  endif
  if linux_count gt 0 then return,candidates[linux_idx[0]]
  return,candidates[0]
end

function gx_libpath_select_makefile,root_path
  ; Prefer source/makefile over repo-root / docs / test Makefiles.
  makefiles=file_search(root_path,'makefile',/fold)
  good=where(makefiles ne '',nmake)
  if nmake eq 0 then return,''
  makefiles=makefiles[good]
  if n_elements(makefiles) eq 1 then return,makefiles[0]
  sep=path_sep()
  source_pat='*'+sep+'source'+sep+'makefile'
  src_idx=where(strmatch(makefiles,source_pat,/fold_case) eq 1,nsrc)
  if nsrc ge 1 then return,makefiles[src_idx[0]]
  ; Next prefer any makefile whose parent directory is named source.
  parent=file_basename(file_dirname(makefiles))
  src_idx=where(strmatch(parent,'source',/fold_case) eq 1,nsrc)
  if nsrc ge 1 then return,makefiles[src_idx[0]]
  ; Prefer lowercase "makefile" (library builds) over "Makefile" (often tests/docs).
  low_idx=where(file_basename(makefiles) eq 'makefile',nlow)
  if nlow ge 1 then return,makefiles[low_idx[0]]
  return,makefiles[0]
end

function gx_libpath_installed_from_dll,root_path,binary_path
  ; When the distribution ships a Windows DLL but no .so, the built library
  ; in ~/gx_binaries keeps that DLL's basename.
  if ~file_test(binary_path) then return,''
  dlls=file_search(root_path,'*.dll',/fold)
  good=where(dlls ne '',ndll)
  if ndll eq 0 then return,''
  dlls=dlls[good]
  candidates=!null
  for i=0L,ndll-1 do begin
    stem=file_basename(file_basename(dlls[i]),'.dll')
    if stem eq '' then continue
    named=[filepath(stem+'.so',root=binary_path),$
           filepath(stem+'_arm64.so',root=binary_path),$
           filepath(stem+'_x86_64.so',root=binary_path)]
    keep=where(file_test(named),nkeep)
    if nkeep gt 0 then candidates=[candidates,named[keep]]
  endfor
  if n_elements(candidates) eq 0 then return,''
  return,gx_libpath_select_so(candidates)
end

function gx_libpath_u32,hex
  ; Build an unsigned 32-bit value from hex digits without signed overflow.
  value=ulong(0)
  digits='0123456789abcdef'
  for i=0,strlen(hex)-1 do begin
    d=strpos(digits,strlowcase(strmid(hex,i,1)))
    if d lt 0 then return,ulong(0)
    value=ishft(value,4)+ulong(d)
  endfor
  return,value
end

function gx_libpath_fnv1a,text
  ; 32-bit FNV-1a, so a source fingerprint fits on one stamp line.
  if n_elements(text) eq 0 then return,''
  if size(text,/tname) ne 'STRING' then return,''
  if text eq '' then return,''
  octets=byte(text)
  hash=gx_libpath_u32('811c9dc5')
  prime=gx_libpath_u32('01000193')
  for i=0UL,n_elements(octets)-1 do hash=(hash xor ulong(octets[i]))*prime
  return,string(hash,format='(Z08)')
end

function gx_libpath_tree_fingerprint,root_path
  ; Identity of a library tree that is not a git checkout.
  patterns=['*.c','*.cc','*.cpp','*.cxx','*.h','*.hpp','*.f','*.f90','*.for',$
            'makefile','Makefile','*.so','*.dll']
  files=!null
  for i=0,n_elements(patterns)-1 do begin
    found=file_search(root_path,patterns[i],/fold)
    good=where(found ne '',ngood)
    if ngood gt 0 then files=[files,found[good]]
  endfor
  if n_elements(files) eq 0 then return,''
  sep=path_sep()
  keep=where(strpos(files,sep+'.git'+sep) lt 0,nkeep)
  if nkeep eq 0 then return,''
  files=files[keep]
  files=files[uniq(files,sort(files))]
  info=file_info(files)
  rows=strarr(n_elements(files))
  for i=0L,n_elements(files)-1 do $
    rows[i]=files[i]+' '+string(info[i].size,format='(I0)')+' '+string(info[i].mtime,format='(F20.3)')
  return,'tree:'+gx_libpath_fnv1a(strjoin(rows,string(10b)))
end

function gx_libpath_source_id,root_path
  ; Git commit of the library checkout, including nested submodules.
  ; A non-git tree falls back to a fingerprint of its build inputs.
  status=1
  spawn,['git','-C',root_path,'rev-parse','HEAD'],head,err,exit_status=status,/noshell
  if (status ne 0) or (n_elements(head) eq 0) then return,gx_libpath_tree_fingerprint(root_path)
  id='git:'+strtrim(head[0],2)
  status=1
  spawn,['git','-C',root_path,'submodule','status','--recursive'],sub,err,exit_status=status,/noshell
  if (status eq 0) and (n_elements(sub) gt 0) then id=id+';'+strjoin(strtrim(sub,2),';')
  return,id
end

function gx_libpath_stamp_path,binary_path,root
  return,filepath(root+'.gxsrc',root=binary_path)
end

function gx_libpath_read_stamp,binary_path,root
  stamp=gx_libpath_stamp_path(binary_path,root)
  if ~file_test(stamp) then return,''
  line=''
  openr,lun,stamp,/get_lun
  readf,lun,line,format='(A)'
  free_lun,lun
  return,strtrim(line,2)
end

pro gx_libpath_write_stamp,binary_path,root,source_id
  if ~file_test(binary_path) then return
  openw,lun,gx_libpath_stamp_path(binary_path,root),/get_lun
  printf,lun,source_id
  free_lun,lun
end

function gx_libpath_needs_refresh,binary_path,root,source_id,reason
  ; 1 when the cached library was produced from a different submodule checkout.
  reason=''
  if source_id eq '' then return,0
  recorded=gx_libpath_read_stamp(binary_path,root)
  if recorded eq source_id then return,0
  if recorded eq '' then $
    reason='has no record of the submodule version that produced it' $
  else $
    reason='was built from a different submodule version'
  return,1
end

function gx_libpath_reuse,path,binary_path,root,source_id,update=update,stale=stale
  ; 1 when path can be returned as the current library.
  ; stale is 1 when path exists but was produced from another submodule version.
  stale=0
  if ~file_test(path) then return,0
  if keyword_set(update) then return,0
  reason=''
  if gx_libpath_needs_refresh(binary_path,root,source_id,reason) then begin
    stale=1
    message,'the '+root+' library in '+binary_path+' '+reason+' and will be rebuilt.',/info
    return,0
  endif
  return,1
end

function gx_libpath_finish,lib_path,binary_path,root,source_id
  if n_elements(lib_path) eq 0 then return,!null
  if size(lib_path,/tname) eq 'UNDEFINED' then return,!null
  if lib_path[0] eq '' then return,!null
  if ~file_test(lib_path[0]) then return,!null
  gx_libpath_write_stamp,binary_path,root,source_id
  return,lib_path
end

function gx_libpath_install_fallback,stage,fallback_libname,binary_path,previous
  ; Copy a staged distribution library into the cache only when no previous
  ; build is available. A failed rebuild keeps the previous file.
  if file_test(previous) then return,''
  if (n_elements(stage) eq 0) or (stage eq '') or ~file_test(stage) then return,''
  if (n_elements(fallback_libname) eq 0) or (fallback_libname eq '') then return,''
  staged=filepath(fallback_libname,root=stage)
  if ~file_test(staged) then return,''
  file_copy,staged,binary_path,/overwrite
  lib_path=filepath(fallback_libname,root=binary_path)
  if ~file_test(lib_path) then return,''
  return,lib_path
end

function gx_libpath_keep,lib_path,previous,binary_path,root,source_id
  ; Return a library from this attempt, or the previous cached file if the
  ; rebuild failed. The stamp is written either way so a failed build is not
  ; repeated on every later call; /update tries again.
  kept=gx_libpath_finish(lib_path,binary_path,root,source_id)
  if n_elements(kept) gt 0 then return,kept
  if ~file_test(previous) then return,!null
  message,'the previous '+root+' library in '+binary_path+' is still in use.',/info
  return,gx_libpath_finish(previous,binary_path,root,source_id)
end

pro gx_libpath_drop_objects,make_root
  ; Object files copied with the checkout are absent from the source id.
  ; make keeps an object that is newer than its .cpp, so a header-only
  ; update would be linked into the library the stamp then records as current.
  objs=file_search(make_root,'*.o')
  if n_elements(objs) eq 0 then return
  if size(objs,/tname) ne 'STRING' then return
  good=where(objs ne '',nobj)
  if nobj eq 0 then return
  file_delete,objs[good],/allow_nonexistent,/quiet
  message,'removing '+strtrim(nobj,2)+' copied object file'+(nobj gt 1?'s':'')+' before make.',/info
end

function gx_libpath,root,update=update,unix=unix
  ;Returns the precompiled WinOS name*.dll from the library distribution.
  ;On Unix, returns name*.so under ~/gx_binaries. A cached library is rebuilt
  ;when it is missing, /update is set, or the submodule checkout that produced
  ;it has changed. A failed rebuild leaves that cached library in place. Its
  ;name comes from a .so in the distribution, or from a shipped .dll when no
  ;.so is distributed.
  if n_elements(root) eq 0 then return,!null
  root_path=(file_search(getenv('gxpath'),root))[0]
  if ~file_test(root_path) then begin
    message,'fatal error: the root path provided does not exist! no valid library path to be returned!',/info
    return,!null
  endif
  lib_path=''
  if !version.os_family eq 'Windows' and ~keyword_set(unix) then begin
    lib_path=file_search(root_path,(!version.arch eq 'x86_64')?'*64*.dll':'*32*.dll')
    lib_path=(lib_path ne '')?lib_path:file_search(root_path,'*.dll')
  endif else begin
    tmpdir=(keyword_set(unix) ? curdir() : getenv('HOME'))
    binary_path=filepath('gx_binaries',root=tmpdir)
    log=filepath(root+'.log',root=binary_path)
    if ~file_test(binary_path) then file_mkdir,binary_path
    source_id=gx_libpath_source_id(root_path)
    source_lib=gx_libpath_select_so(file_search(root_path,'*.so',/fold))
    libname=''
    lib_path=''
    if file_test(source_lib) then begin
      libname=file_basename(source_lib)
      lib_path=filepath(libname,root=binary_path)
    endif
    installed=gx_libpath_installed_from_dll(root_path,binary_path)
    previous=''
    if file_test(installed) then previous=installed
    if file_test(lib_path) then previous=lib_path
    stale_so=0
    stale_dll=0
    if gx_libpath_reuse(lib_path,binary_path,root,source_id,update=update,stale=stale_so) then return,lib_path
    if (installed ne lib_path) and gx_libpath_reuse(installed,binary_path,root,source_id,update=update,stale=stale_dll) then return,installed
    stale=stale_so or stale_dll
    ; Install a shipped library without compiling only when the cache is not
    ; being refreshed. A refresh must leave the working build untouched until
    ; make succeeds.
    if ~keyword_set(update) and ~stale then begin
      if file_test(source_lib) and ~file_test(lib_path) then $
        file_copy,source_lib,binary_path,/overwrite,/force
      installed=gx_libpath_installed_from_dll(root_path,binary_path)
      if file_test(installed) then return,gx_libpath_finish(installed,binary_path,root,source_id)
    endif
    makefile=gx_libpath_select_makefile(root_path)
    if ~file_test(makefile) then begin
      ; Nothing to compile. The shipped library is the update.
      if file_test(source_lib) then $
        file_copy,source_lib,binary_path,/overwrite,/force
      if libname ne '' then lib_path=filepath(libname,root=binary_path)
      if file_test(lib_path) then begin
        message,'warning: no makefile found! The distribution library was copyed instead to '+binary_path,/info
        return,gx_libpath_finish(lib_path,binary_path,root,source_id)
      endif else begin
        if ~file_test(previous) then $
          message,'fatal error: no distributed library or makefile found, no valid library path to be returned!',/info
        return,gx_libpath_keep('',previous,binary_path,root,source_id)
      endelse
    endif
    make_root=filepath(file_basename(root_path),root=tmpdir)
    if file_test(make_root) then spawn,('rm -r '+make_root)
    message,'copying "'+root_path +'" to "'+make_root+'"',/info
    file_copy,root_path,tmpdir,/overwrite,/force,/recursive
    ; Move shipped .so files out of the build tree so a failed make cannot be
    ; mistaken for a successful rebuild. Stage them beside the cache, not in
    ; it, so a failed rebuild still returns the previous library.
    dist_libs=file_search(make_root,'*.so',/fold)
    dist_good=where(dist_libs ne '',ndist)
    fallback_libname=libname
    stage=''
    if ndist gt 0 then begin
      dist_libs=dist_libs[dist_good]
      preferred=gx_libpath_select_so(dist_libs)
      if file_test(preferred) then fallback_libname=file_basename(preferred)
      stage=filepath(root+'.gxdist',root=binary_path)
      if file_test(stage) then file_delete,stage,/recursive,/allow_nonexistent,/quiet
      file_mkdir,stage
      for i=0L,n_elements(dist_libs)-1 do begin
        if file_test(dist_libs[i]) then $
          file_move,dist_libs[i],stage,/overwrite
      endfor
    endif
    makefile=gx_libpath_select_makefile(make_root)
    if ~file_test(makefile) then begin
      message,'fatal error: makefile disappeared after copy to '+make_root,/info
      lib_path=gx_libpath_install_fallback(stage,fallback_libname,binary_path,previous)
      if file_test(stage) then file_delete,stage,/recursive,/allow_nonexistent,/quiet
      if file_test(make_root) then spawn,('rm -r '+make_root)
      return,gx_libpath_keep(lib_path,previous,binary_path,root,source_id)
    endif
    message,'using makefile: '+makefile,/info
    gx_libpath_drop_objects,make_root
    cd,file_dirname(makefile),current=cdr
    ; Capture stdout and stderr for diagnosis.
    spawn,'make > "'+log+'" 2>&1'
    cd,cdr
    built_lib=gx_libpath_select_so(file_search(make_root,'*.so',/fold))
    if file_test(built_lib) then begin
      libname=file_basename(built_lib)
      file_copy,built_lib,binary_path,/overwrite
      lib_path=filepath(libname,root=binary_path)
      message,libname+' succesfully built and copied to '+binary_path,/info
    endif else begin
      lib_path=gx_libpath_install_fallback(stage,fallback_libname,binary_path,previous)
      if (lib_path ne '') and file_test(lib_path) then $
        message,fallback_libname+' could not be built on this system! The distribution library was copied instead to '+binary_path,/info
      if (lib_path eq '') and ~file_test(previous) then $
        message,'fatal error: distributed library or makefile missing, no valid library path to be returned!',/info
    endelse
    if file_test(stage) then file_delete,stage,/recursive,/allow_nonexistent,/quiet
    if file_test(make_root) then spawn,('rm -r '+make_root)
    return,gx_libpath_keep(lib_path,previous,binary_path,root,source_id)
  endelse
  return,(file_test(lib_path[0]) ? lib_path : !null)
end
