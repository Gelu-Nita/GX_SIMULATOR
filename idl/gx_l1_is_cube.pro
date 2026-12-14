function gx_l1_is_cube, data
  ; A stored length-to-start is usable only as a 3-D cube. A missing value
  ; stays absent instead of being replaced by an empty volume array.
  if n_elements(data) eq 0 then return,0
  return,(size(data))[0] eq 3
end
