# Selective heating

Selective heating gives a different weight to a field line according to the kind of photosphere at its feet. The weight is a number per voxel. In a heating formula that number is the symbol `mask`.

The default formulas do not use it. Changing the seeds or the table does nothing to `Q` until the formula multiplies by `mask`. One place is enough:

```idl
q0 = q[0]*mask
```

or, if `q0` should stay a constant,

```idl
Q = q0*(B/q[1])/(L/q[2])^0.75*mask
```

Using `mask` in both expressions squares the weight. The symbol conventions for `q0` and `Q` are in [EBTEL heating formulas](ebtel_heating_formulas.md).

The heating panel has two controls for this, beside the formula boxes:

- **Selective Heating Mask**, the 7×7 table
- **Selective Seeds**, the seven class weights that fill that table

The slice display can show **Mask**, which is this per-voxel weight, next to `Q0` and `Q`.

## Where the class of a foot comes from

Each photospheric pixel is given an integer class by `decompose`, from the line-of-sight field and the continuum. The result is kept as a reference map named `BASE CHROMO_MASK` or `CEA-CHROMO MASK`. A model without one of those maps has `mask = 1` on every closed line, so selective heating is off.

The class numbers are the same ones shown for a field line's connectivity:

| Code | Class | Table row |
|------|--------|-----------|
| 1 | internetwork (`IN`) | 0 |
| 2 | network (`NW`) | 1 |
| 3 | enhanced network (`ENW`) | 2 |
| 4 | plage (`PL`) | 3 |
| 5 | facula (`FAC`) | 4 |
| 6 | penumbra (`PEN`) | 5 |
| 7 | umbra (`UMB`) | 6 |

A code of 0 means the pixel was not given one of these classes. The table lookup uses codes 1 through 7.

`decompose` builds the map in this order. A later rule replaces an earlier one on the same pixel.

The quiet-Sun continuum level is the mean continuum of pixels with `|B| < 10` G. Two more cuts, `cutoff_b` and `cutoff_f`, are the 75th and 97th percentiles of the continuum among pixels brighter than 0.9 times that quiet level.

| Class | Rule |
|-------|------|
| Umbra | continuum ≤ 0.65 × quiet level |
| Penumbra | 0.65 × quiet level < continuum ≤ 0.90 × quiet level |
| Enhanced network | `cutoff_f` < continuum ≤ 1.19 × quiet level |
| Network | `cutoff_b` < continuum ≤ `cutoff_f` |
| Internetwork | 0.90 × quiet level < continuum ≤ `cutoff_b` |
| Plage | continuum > 0.95 × quiet level, continuum ≤ `cutoff_f`, and `|B| > 30` G |
| Facula | continuum > 1.01 × quiet level and `|B| > 30` G |

Plage and facula are applied last, so a bright strong-field pixel is plage or facula even if an earlier rule had called it network.

## Closed lines

For a closed line the weight is one cell of the 7×7 table:

```text
mask = table[class(foot1) - 1, class(foot2) - 1]
```

Every voxel that carries that line receives the same weight. The table is meant to be symmetric, and the panel keeps it so: editing one off-diagonal cell copies the value to the transposed cell.

## Seeds and the table

The **Selective Seeds** values are one weight per class. The shipped defaults are

```text
IN 1.0    NW 1.0    ENW 1.0    PL 1.1    FAC 1.2    PEN 1.3    UMB 1.4
```

While the table is still tied to the seeds, cell `(i, j)` is the product of the two class weights. The umbra–umbra cell is the exception. It is not `1.4 × 1.4`. It is the separate value `UMB2UMB`, default `0.1`.

Editing any seed rebuilds the whole table from those products and from `UMB2UMB`. Editing a cell of the table by hand detaches it from the seeds: the edited table is then the one that is used. A later edit of a seed attaches the table to the seeds again and replaces the hand edits.

## Open lines

Closed lines are the default. **Heat Open Lines** adds the open-line voxels and gives them a weight as well.

An open line has one photospheric end. The class seed of that lower end is the base weight. It is multiplied by an IDL expression, shown next to the checkbox. The default expression is

```idl
1.1 - z/max(z)
```

`z` is the vertical index of the other end of the line, so the default weight is smaller when that end is higher in the box. The expression may also use `Bx`, `By`, `Bz`, `alpha`, and `curlb` at the voxel. **Reset to default** restores `1.1-z/max(z)`. The expression is checked before it is stored. An invalid one is left unchanged.

This open-line expression is not the `q0` or `Q` formula. It only builds the `mask` value on open-line voxels. Those voxels then go through the same `q0` and `Q` formulas as the closed lines, with that `mask`.

## What the external renderer does

The microwave and EUV libraries used outside this panel do not read the Selective Heating Mask. `ComputeMW` and `ComputeEUV` recompute

```text
Q = Q0 * (B/B0)^a / (L/L0)^b
```

and, only when an `SHtable` argument is passed, multiply by `SHtable[class(foot1)-1, class(foot2)-1]`. The class numbers are the same 1–7 codes, taken from the model's chromospheric mask. The examples use the same default products as the panel, including `0.1` for umbra–umbra.

The `Q` in that expression is computed from the scalar `Q0` passed to the renderer (`coronaparms.Q0`). It is not the `Q` array stored by the heating panel, so a `mask` factor in the GX formula is not already part of it. Pass the matching `SHtable` when that recomputation should apply selective heating. With no `SHtable`, the library leaves this recomputed `Q` unweighted.
