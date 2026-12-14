function gx_l1_is_vector, data, nexpect
  ; An array of line distances. A scalar marks the property as absent.
  if n_elements(data) eq 0 then return,0
  if (size(data))[0] lt 1 then return,0
  if n_elements(nexpect) eq 1 then if n_elements(data) ne nexpect then return,0
  return,1
end
