function gx_formula_uses_l1, formula
  ; True when formula contains the heating symbol L1 as its own name.
  if n_elements(formula) eq 0 then return,0
  if size(formula,/tname) ne 'STRING' then return,0
  text=strupcase(formula[0])
  n=strlen(text)
  pos=0
  name_chars='ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_'
  while pos lt n do begin
    hit=strpos(text,'L1',pos)
    if hit lt 0 then return,0
    before_ok=hit eq 0
    if ~before_ok then before_ok=strpos(name_chars,strmid(text,hit-1,1)) lt 0
    after=strmid(text,hit+2,1)
    after_ok=after eq ''
    if ~after_ok then after_ok=strpos(name_chars,after) lt 0
    if before_ok and after_ok then return,1
    pos=hit+2
  endwhile
  return,0
end
