# EBTEL heating formulas

This note is the convention used by the heating formulas in GX Simulator. The formulas are the two expressions on the **EBTEL Heating Parameters** panel. They are evaluated by `gxVolume::SetQ0` and `gxVolume::SetQ`.

The original B and L parametrization is the one in [Nita et al. 2018](https://doi.org/10.3847/1538-4357/aaa4bf). `tilt`, `gamma`, and `Bv` were added so that a formula suggested by James Klimchuk (personal communication, 20 November 2026) can be entered with the symbols defined below.

## The two expressions

The panel has a coefficient array `q` and two formulas.

| Box | Result | Default text |
|-----|--------|----------------|
| `q0 =` | base heating factor `Q0` | `q[0]` |
| `Q  =` | volumetric heating rate `Q` | `q0*(B/q[1])/(L/q[2])^0.75` |

`q0` is evaluated first. `Q` is evaluated immediately afterward, so `Q` sees the `Q0` just computed. Editing either formula, or the `q` array, runs both steps again. A formula that fails to evaluate is put back to the previous text.

Both results are one number per closed-line voxel. Open field lines are not given these values.

## Length

This is the convention that is easiest to get wrong.

`GetLoopsGeometry` returns the stored length and, when the model has it, `L1`. Both are still in the stored units. `SetQ` and `SetQ0` convert them in the same place, immediately before the formula runs:

```idl
L  = gx_rsun() * (stored length) / 2
L1 = gx_rsun() * (stored distance from the start)
```

`gx_rsun()` is the solar radius in centimeters, so **`L` is the loop half-length in cm**, from one foot to the apex. That is the length EBTEL itself uses. The same half-length is what the DEM/DDM table and the analytical solution receive.

A formula written for the full strand length must say `2*L`. The formulas cited below are of that kind.

`L1` is the distance along the line from its start to this voxel, in cm, and it is **not** divided by 2. It is 0 at the start and `2*L` at the other end.

The start is the end reached by tracing along **B**. The other end is the one reached by tracing against **B**. At a chromospheric crossing, tracing along **B** is moving downward, so the start foot is the negative foot, the one where `Bz` points down when `z` increases upward. The other foot is the positive foot. The tracer does not inspect the sign of `Bz`. That sign is a consequence of the direction of the trace.

On an open line the start is not necessarily a photospheric foot. It is the boundary that lies in the direction of **B**, which can be a side or the top of the box.

`L1` is present only when the field lines were traced with a library that stored a length-to-start for every voxel. A formula that names `L1` on a model without that data is rejected and left unchanged.

Before the conversion to centimeters, a stored length shorter than one vertical grid step is set to 0, so the formula sees `L = 0` on that voxel. The source still marks this cutoff for revisiting. A formula that divides by `L` is undefined there.

## Heating rate

`Q` is the volumetric heating rate passed to EBTEL, in the units of the selected EBTEL table. For the standard tables that is erg cm^-3 s^-1. `Q0` is whatever the `q0` formula returns. With the default `q0` formula, `Q0` is the constant `q[0]` in those same units.

`B` is the total field averaged along the line, `<B>`, in the units of the box field. On a standard HMI box that is gauss. It is not the field at the voxel.

## Symbols

Names are case-insensitive: `L` and `l` are the same variable, and so are `Bv` and `bv`.

### Available in both formulas

| Name | Meaning |
|------|---------|
| `q` | The five coefficients. `q[0]` through `q[4]`. |
| `B` | Line-averaged total field `<B>`. |
| `L` | Half-length, cm. Full length is `2*L`. |
| `L1` | Distance from the start of the line, cm. Not halved. It is 0 at the end reached along `B` and `2*L` at the other end. |
| `alpha` | Force-free parameter `(B·∇×B)/B²` at the voxel. |
| `curlb` | Magnitude of ∇×B at the voxel. |
| `mask` | Selective-heating weight for this voxel. See [Selective heating](selective_heating.md). The default formulas do not multiply by it. |

`alpha` and `curlb` come from a grid curl whose step is the cell size divided by the largest cell size, so they are in those grid units.

### Available only in the `Q` formula

`B`, the stored length, `tilt`, `gamma`, `Bv`, and `L1` are all read in `GetLoopsGeometry`. `tilt`, `gamma`, and `Bv` are computed when the `Q` text contains one of those names. The `q0` formula receives `B`, `L`, and `L1` from that same geometry, and does not receive `tilt`, `gamma`, or `Bv`.

| Name | Meaning |
|------|---------|
| `Q0` | Value returned by the `q0` formula. |
| `tilt` | Average `\|cos θ\|` at the two feet. `θ` is the angle between `B` and the vertical, so `tilt = 0.5*(|Bz|/|B| at foot 1 + |Bz|/|B| at foot 2)`. |
| `gamma` | Expansion factor `0.5*(|B|_foot1 + |B|_foot2) / <B>`. |
| `Bv` | Average vertical field at the two feet, `0.5*(|Bz|_foot1 + |Bz|_foot2)`, in the same units as `B`. |

The absolute value is required. The two feet of a closed line have `Bz` of opposite sign, and without it the average would cancel.

`tilt`, `gamma`, and `Bv` belong to the line recorded for the voxel. They are fixed by the two chromospheric ends and by `<B>`. They are not the tilt or expansion at the point where the line crosses the voxel. `B` and `L` are properties of that same line. `L1` is this voxel's distance from the start of that line, as defined above.

## Coefficients

The interactive default, including **Reset to default**, is

```idl
q = [0.000415, 100, 1e9, 0, 0]
```

| Element | Role in the default formula |
|---------|------------------------------|
| `q[0]` | `Q0`, erg cm^-3 s^-1. |
| `q[1]` | Reference field, 100 G. |
| `q[2]` | Reference half-length, 10^9 cm. |
| `q[3]`, `q[4]` | Unused by the default text. Free for a user formula. |

So the default heating rate is

```idl
Q = Q0 * (B/100) / (L/1e9)^0.75
```

with `Q0 = 4.15e-4`. The `L` in that expression is the half-length.

A model imported by `gx_box2model` starts from a different pair: `q = [0.0001, 100, 1e9, 0, 0]`, `q0 = q[0]`, and `Q = q0*(B/q[1])/(L/q[2])`, which is an exponent of 1 on the length term rather than 0.75. The symbols mean the same thing.

## How to write a formula

The text is one IDL expression. The result must have one element per closed voxel. A scalar is rejected.

Use `*` for multiplication and `^` for a power. IDL `and` and `or` do not stop early: both sides are always evaluated. Use the documented names. Other names can collide with variables used internally while the expression is evaluated.

## From `Q` to density and temperature

Once `Q` is stored, the coronal `n` and `T` on the closed lines are computed in one of two ways. Both receive this `Q` and this half-length `L`.

**EBTEL table.** The selected DEM or DDM table is interpolated at `(Q, L)`. On the heating panel the scatter plot shows the full length, `gx_rsun()` times the stored length, and draws the table at twice the table's `L`, so that axis matches the full length.

**Analytical steady state**, when that option is selected:

```idl
T = 74 * (Q/1e4)^(2./7.) * L^(4./7.)
n = nscale * 1.3e6 * T^2 / L
T = Tscale * T
```

`nscale` and `Tscale` are the volume scale factors. `L` is again the half-length in cm.

## Examples

A constant heating rate:

```idl
q[0]
```

The default, written out:

```idl
q[0]*(B/q[1])/(L/q[2])^0.75
```

A formula suggested by James Klimchuk (personal communication, 20 November 2026) for nanoflare heating uses the full strand length and a photospheric speed `V`. `V` is not a field-line quantity. When it is taken to be constant it is included in `Q0` (`q[0]`):

```idl
q[0] * Bv * B^a / (2*L)^b * gamma^c
```

The same communication gives these exponents:

| Case | `a` | `b` | `c` | `Q` text |
|------|-----|-----|-----|----------|
| Critical angle | 1 | 1 | 0 | `q[0]*Bv*B/(2*L)` |
| Loss of equilibrium | 1 | 2 | 0.5 | `q[0]*Bv*B/((2*L)^2)*gamma^0.5` |
| Multi-strand MHD | 1 | 1.5 | left open | `q[0]*Bv*B/((2*L)^1.5)*gamma^c` |

For the multi-strand case, replace `c` by a number or by `q[3]`.

A formula suggested in the same communication for wave heating is

```idl
q[0] * B^a / (2*L)^b * gamma^c * tilt
```

with `a = 2`. The exponents `b` and `c` given there are `b = 1`, `c = 0` for the critical-angle case, `b = 2`, `c = 0.5` for loss of equilibrium, and `b = 1.5` with `c` left open for multi-strand MHD.
