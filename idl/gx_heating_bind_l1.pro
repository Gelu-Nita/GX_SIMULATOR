function gx_heating_bind_l1, formula, raw, idx, n_idx, closed, vol, l1
  ; Define L1 in the caller's scope when formula uses it. Returns 0 when the
  ; formula needs L1 and this model does not have length-to-start data.
  ; L1 is the distance from the line start, in cm. L remains the half-length.
  if ~gx_formula_uses_l1(formula) then return,1
  if ~gx_l1_is_vector(raw,n_elements(idx)) then return,0
  saved=vol
  vol[*]=0
  vol[idx]=raw
  l1=gx_rsun()*(vol[n_idx])[closed]
  vol=temporary(saved)
  ; A non-finite distance is a voxel class that was never stored. Zero is a
  ; real position, at the start of the line, so it is not used as that marker.
  if n_elements(l1) eq 0 then return,0
  if total(finite(l1)) ne n_elements(l1) then return,0
  return,1
end
