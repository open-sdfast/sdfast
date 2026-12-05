# Nested spheres

A smaller inner sphere moves in the interior of a larger hollow sphere, or
along its inside surface. The outer sphere is fixed to ground. The inner
sphere may be:

1. free in the interior,
2. rolling along the inside surface, or
3. slipping along the inside surface.

Most of `sphere.c` recognizes and implements the transitions among those
three conditions. Collisions are impacts with a coefficient of restitution.
Static and dynamic friction model slipping, both along the surface and at a
point during an impact. Rolling resistance is not modeled. The outer sphere
does not move relative to ground.

## Model

Attaching the inner sphere to ground with one six-degree-of-freedom joint
would leave the spherical coordinates for user code to derive. This model
composes joints, through two massless frames, so SD/FAST writes the
spherical coordinates directly.

```
                 .---.              y
               / INNER \            |               |
               |   O   |            |____x          | gravity -9.8y
               \       /           /                V
         OUTER   `---'            z
```

`LATLONG` is attached at the center of the outer sphere by a U-joint (two
rotational degrees of freedom). The first coordinate rotates about x, the
second about z. Neither axis is vertical. If the first U-joint axis were
parallel to the slider (the y axis), the chart would be singular on that
axis. A drop from the center lands on that singularity, and friction from a
spin about z would then have no horizontal velocity to push against, so the
impact would stop the spin instead of starting a sideways bounce. Spins
about x and about z are symmetric with the axes chosen here.

`RADIUS` is attached to `LATLONG` by a sliding joint along the `RADIUS`
local y direction. That coordinate is the distance from the outer-sphere
center to the inner-sphere center. The inner sphere is attached to `RADIUS`
by a ball joint at its center.

In the reference configuration, every coordinate is zero and the inner
sphere is at the center of the outer sphere. Setting the `RADIUS` coordinate
to `R_OUTER - R_INNER` and leaving the other coordinates at zero puts the
inner sphere in contact at the top. A 90 degree rotation about z puts the
center on the equator (the -x axis). Zero angles are the top, not the
equator.

Three constraints keep the inner sphere from penetrating the outer sphere,
and, while it should be rolling, from slipping in two directions. They are
turned on and off as the condition changes. The non-penetration constraint
is enabled while the sphere is rolling or sliding on the inner surface. The
two no-slip constraints are enabled only while rolling.

Non-penetration uses prescribed motion on the `RADIUS` slider. While the
spheres should stay in contact, the inner sphere is held at the radius that
just touches the outer sphere. The sign of that multiplier is watched, and
the prescribed motion is turned off if it would keep the inner sphere from
moving back into the interior.

The no-slip constraints are user constraints. They are enabled only while
the spheres should be rolling. The multiplier force is compared with the
static friction coefficient times the normal force. If it is larger, the
constraints turn off and the sphere slips.

The variable-step integrator advances time and locates the transitions among
free, rolling, and slipping, so one step does not contain a transition. The
root finder solves the impact, and it also removes residual slip velocity
when slipping becomes rolling. Sliding friction forces are solved by
fixed-point iteration.

## Files

- `sphere.sd` is the SD/FAST input.
- `sphere.c` is the user-written driver.
- `sphere_defs.h` is generated. `sphere.c` includes it and takes `NQ`,
  `NU`, and `NC` from its `SD_NQ`, `SD_NU`, and `SD_NC` macros.

## Build and run

From this directory:

```sh
sdfast -lc -ge sphere.sd
cc -std=c17 -Wall -Wextra -Wpedantic -Werror -c sphere.c
cc -std=c17 -Wall -Wextra -Wpedantic -Werror -c sphere_dyn.c \
    sphere_sar.c sdlib.c
cc -o sphere sphere.o sphere_dyn.o sphere_sar.o sdlib.o -lm
./sphere
```

`-lc` writes ANSI C. `-ge` generates the dynamics file, the analysis file,
the library, and `sphere_defs.h`. That header has to sit next to `sphere.c`,
or the compiler needs `-I` pointing at the directory that contains it.
`sphere.c` and the generated `.c` files are compiled as C17.

The program prompts for:

1. the static and dynamic coefficients of friction,
2. the coefficient of restitution for impacts,
3. the initial radial position and radial velocity of the inner sphere,
4. the initial rotation about z and its rate,
5. the initial rotation about x and its rate, and
6. the initial angular velocity of the inner sphere, in the `INNER` frame
   (the same as ground when the ball orientation is the identity).

Inputs are not checked. They need to satisfy:

```
     0 <= static friction coef  <= 1
     0 <= dynamic friction coef <= static coef
     0 <= coefficient of restitution <= 1
    -1 <= radial position       <= 1     meters
     0 <= rotation about z      <= 180   degrees
  -180 <= rotation about x      <= 180   degrees
```

If the initial radial position is 1, the radial velocity must be less than
or equal to 0. If it is -1, the radial velocity must be greater than or
equal to 0.

## Sample inputs

Start at the top with no velocity and drop straight down. The inner sphere
bounces through the center, losing energy on each bounce, and comes to rest
at the bottom in a little less than six seconds.

```
static = 1
dynamic = 1
restitution = 0.8
radial position and velocity: 1 0
rotation about z and its rate: 0 0
rotation about x and its rate: 0 0
angular velocity: 0 0 0
```

Start 45 degrees down from the top, toward -x (a 45 degree rotation about
z), touching the outer sphere with no initial velocity. The sphere falls
through the interior, contacts again on the far side, and bounces down the
inner surface until it rolls. It then rolls back and forth near the bottom.
There is no further energy loss, because rolling friction is not modeled.

```
static = 0.9
dynamic = 0.8
restitution = 0.8
radial position and velocity: 1 0
rotation about z and its rate: 45 0
rotation about x and its rate: 0 0
angular velocity: 0 0 0
```

Start at the equator (90 degrees about z, which puts the center on the -x
axis), with an angular rate of 2 rad/s about that axis and no inertial
angular velocity of the ball. The arm rate is a spin about z and has to be
cancelled by the ball's own angular velocity. The sphere slips for a while,
builds angular velocity, and then rolls. After it rolls high enough it slips
again and falls back into the interior. It keeps bouncing, rolling, and
slipping for the whole 10 second simulation. Run longer and it settles into
rolling. Some messages report numerical difficulty. They are inconsequential
here.

```
static = 0.9
dynamic = 0.8
restitution = 0.8
radial position and velocity: 1 0
rotation about z and its rate: 90 2
rotation about x and its rate: 0 0
angular velocity: 0 0 -2
```

## Four-bar

This is Tutorial 1 from the SD/FAST manual. A simple mechanism is
assembled, initialized, and simulated. The C driver is `fbarc.c`.
Reading that tutorial is the best explanation of those steps. A Fortran
example lives in `examples/fortran`.

### Files

- `fbar.sd` is the SD/FAST input.
- `fbarc.c` is the user-written driver. It includes `fbar_defs.h`.
- `sdfast -lc -ge fbar.sd` also writes the dynamics file, the analysis
  file, the information file, and `sdlib.c`.

On Linux and macOS those names are `fbar_dyn.c`, `fbar_sar.c`, and
`fbar_info`. On Windows they are `fbar_d.c`, `fbar_s.c`, and `fbar_i`.
`fbar_defs.h` keeps that name on every platform.

### Build and run

From this directory, on Linux or macOS:

```sh
sdfast -lc -ge fbar.sd
cc -std=c17 -Wall -Wextra -Wpedantic -Werror -c fbarc.c
cc -std=c17 -Wall -Wextra -Wpedantic -Werror -c fbar_dyn.c \
    fbar_sar.c sdlib.c
cc -o fbar fbarc.o fbar_dyn.o fbar_sar.o sdlib.o -lm
./fbar
```

`fbar_defs.h` has to be in this directory, or on the compiler's include
path, because `fbarc.c` includes it. The program reads no input. On
Windows, compile `fbar_d.c` and `fbar_s.c` instead. MSVC uses `.obj`
rather than `.o`.
