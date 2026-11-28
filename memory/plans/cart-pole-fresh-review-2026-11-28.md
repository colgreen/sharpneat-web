# Cart-pole article follow-up plan

## Review baseline

- Reviewed on 2026-11-28 at `7962b37c2e38f36eb746046e79455d6accbb71bb` on `task/cart-pole-derivation-review`. The worktree was clean at the start and end of the review.
- Article under review is [Equations of Motion for the Cart and Pole Control Task](../../public/research/cart-pole/cart-pole-equations.html). The reviewer read the memory summary and map, worked through the article in reading order, and recorded an initial assessment before opening the detailed [earlier review records](../cart-pole-equations.md).
- Assume a motivated sixth-form maths student who knows basic algebra, calculus, trigonometry, and summation notation and has little prior mechanics.
- The sequence from model and geometry to balances, uniform-pole specialization, and cart-first evaluation is sound. The checks found no error in recommended equations (48)–(51). The main teaching bottleneck is the step from identifying forces to taking moments about the moving pivot. The highest-priority finding concerns the interpretation of Table 5.
- All seven items are open for discussion. Agree on each focused change and its verification before editing the article. Keep the symbols, sign conventions, and equation numbers already in use wherever the agreed change allows.

## Findings in execution order

Finding numbers refer to the original review. Verify findings 1 and 5 in the same numerical rerun because both concern the §6.2 experiment. Clarify the relative and absolute acceleration before connecting Figure 3 to the pivot moment balance. Then update the integration recipe and walk the main reading routes through it. Finish with the optional friction and historical material.

### Finding 1 (high) — Table 5 reports crossings within search brackets

**Where and why.** [§6.2, Table 5](../../public/research/cart-pole/cart-pole-equations.html#integration) asks how large the timestep can be. The implementation expands a bracket until a candidate passes, then uses binary search. The table values reproduce, but for Euler the endpoint error passes at much coarser timesteps too. The ratios compare the three reported values and should be described in that scope.

**Evidence already checked.** At 1,613 Euler steps, $\tau=15/1613\approx0.00929944$ s and $\theta(15)\approx2.88743721028$ rad. The signed endpoint error is about $-0.002208$ rad, inside the strict $0.01$ rad tolerance. This timestep is about 746 times the reported Euler timestep. Against RK4 with 128 substeps per Euler step, the maximum absolute angle difference on the Euler grid is about $3.466$ rad, near $t=9.309$ s. A scan of every Euler count from 1 through 10,000 found passing counts at 1,613, 2,146–2,147, and 4,103–4,116. A separate check of every coarser integer count for Heun and RK4 found no earlier pass for either of those two methods in this experiment. The review did not exhaustively map the Euler acceptance region at finer timesteps.

**Proposed change and verification.** Keep the reproducible table rows and describe them as crossings in their search brackets. Use the 1,613-step case to show how endpoint agreement can coexist with a large trajectory error. Rerun the reported adjacent counts, the coarser Euler case, and the Euler scan. Check that the question, caption, ratio discussion, and conclusion all describe the same metric and search scope. Reproduction inputs and baseline outputs are below.

### Finding 5 (medium) — Match the energy diagnosis to the measured quantity

**Where and why.** [§6.2, Figures 5–6](../../public/research/cart-pole/cart-pole-equations.html#integration) plots angle. A pole-angle peak identifies a moment when the pole’s angular speed is near zero, while the cart may still carry kinetic energy. The full-state rerun confirms energy gain for the two coarser Euler runs.

**Evidence already checked.** The mechanical energy changes from 0 to about $+0.133487$ J at $0.005$ s and $+0.439176$ J at $0.01$ s over the 15-second Euler runs. At $0.001$ s, the net changes are about $-0.135175$ J for Euler and $-0.191671$ J for RK4. Euler at $0.001$ s has some individual steps with increased energy despite the net decrease.

**Proposed change and verification.** Describe the amplitude and phase behaviour visible in the plots. Give the separately computed energy changes if retaining the energy diagnosis. Recompute $E$ from each complete simulated state using the expression below, then check the sign and size of the changes against the continuous power balance.

### Finding 4 (medium) — Keep the centripetal explanation in the pivot-relative frame

**Where and why.** In [§§3.1–3.2](../../public/research/cart-pole/cart-pole-equations.html#derivation), equations (5)–(6) give motion of G relative to P. The adjacent $F_c=mr\omega^2$ aside can be read as the radial component of the actual resultant force even when the pivot accelerates.

**Proposed change and verification.** Describe the inward relative acceleration as $r\dot\theta^2$. Introduce the force interpretation after adding the pivot acceleration in (7)–(8). Check the horizontal, instantaneously stationary pole with a nonzero rightward cart force. The relative radial term vanishes and the absolute radial component includes the cart acceleration along PG. This limit was checked in the review.

### Finding 3 (medium) — Connect Figure 3 to the moments about P

**Where and why.** [Figures 2–3](../../public/research/cart-pole/cart-pole-equations.html#combinedForces) show the combined and isolated systems. Figure 3’s caption correctly uses the hinge force’s moment about G to establish the direction of angular acceleration and $M_i$. The derivation in §3.5 changes the moment centre to P. A beginner has to connect those two readings while keeping clockwise-positive angle and anticlockwise-positive moment straight.

**Evidence already checked.** The rendered Figure 3 shows the hinge force acting through P, the weight producing a clockwise moment about P, the pictured inertial force producing an anticlockwise moment about P, and the pictured body inertial moment pointing clockwise. The isolated-pole caption gives an example direction for $M_i$.

**Proposed change and verification.** Add a brief walk through those four terms about P near the figure or at the start of §3.5. Trace the force lines of action on the rendered diagram and check the signs against (13)–(17). Confirm that a reader can explain how the same hinge force has a moment about G and zero moment about P.

### Finding 2 (medium) — Carry the applied force into the integration recipe

**Where and why.** The [reading routes](../../public/research/cart-pole/cart-pole-equations.html), [§§5.2–5.3](../../public/research/cart-pole/cart-pole-equations.html#recommended), and [§6.3](../../public/research/cart-pole/cart-pole-equations.html#integration) provide a clear cart-first, same-state update. The Euler steps omit obtaining $f(t_n)$, the RK paragraph leaves force handling across stages implicit, and the multiple-pole route ends at §5.3. A reader implementing a varying or controlled force has to infer how it enters the loop.

**Proposed change and verification.** Link both routes to §6.3 and include the input explicitly. Evaluate a prescribed time-varying force at the RK stage time, or reuse the current command throughout a step if the controller holds it. For a one-step check, use the Table 4 initial state with $f=1$ N and $\tau=0.01$ s. Forward Euler leaves $x$ and $\theta$ at their initial values for this update and gives $\dot x\approx0.00909091$ m/s and $\dot\theta=0.147$ rad/s. The independent balance check established the accelerations underlying this expected result. When revising, run the one-step example through the written recipe and verify that (50)–(51) with one pole give the same update as (48)–(49).

### Finding 6 (low) — Describe the reduction in track load at upright precisely

**Where and why.** The note following [(22) in §3.7.1](../../public/research/cart-pole/cart-pole-equations.html#cartFrictionModels) describes the upright pole as pulling up on the cart. Equations (22) and (29) give $(\mathbf N_P)_y=m(r\dot\theta^2-g)$ at upright. The speed term always reduces the track load relative to its static value. The net vertical hinge force is downward at low speeds.

**Proposed change and verification.** Describe the load reduction and reserve “pulls upward” for $r\dot\theta^2>g$. Substitute zero speed and speeds on either side of the threshold into (22) and (29), within the model’s contact regime. The vertical and hinge force balances were independently checked during the review.

### Finding 7 (low) — Make the inferences in the historical mappings explicit

**Where and why.** The [Barto](../../public/research/cart-pole/cart-pole-equations.html#appendixD) and [Wieland](../../public/research/cart-pole/cart-pole-equations.html#appendixE) mapping tables present friction units under “source symbol and value.” The originals print the coefficient values without units. Both sources give $l$ as half the pole length. The equations imply pivot inertia consistent with the slender uniform rod. Wieland’s table describes angle measured from vertical. The direction of the cart-coupling term in (10) implies the clockwise-positive mapping for the local axes.

**Evidence already checked.** Compared the published displays, values, and integrator descriptions with primary-source scans. Barto’s Figure 1 shows the clockwise direction from upright, and its printed negative $g$ conflicts with the gravity term in its pole equation. Wieland’s negative $g$ maps consistently to the local positive magnitude. Both source forms agree algebraically with the local uniform-pole equations after applying the appropriate gravity and friction mappings. [Barto et al., pp. 838 and 845–846](https://doi.org/10.1109/TSMC.1983.6313077), [Wieland, pp. 100–101](https://citeseerx.ist.psu.edu/document?doi=8d49ac0ec35b434747118f045d4098f822b92aa1&repid=rep1&type=pdf)

**Proposed change and verification.** Mark the friction units as deductions from the equations and describe the uniform-rod inertia as an inferred equivalence. State the basis of the angular mapping in Appendix E. Verify against the scans, dimensions, a small positive tilt, and a rightward acceleration with the pole upright. The sign used in the original Barto simulation code remains unresolved.

## Verification record

### Mechanics and reading routes

- Reconstructed the combined horizontal and individual pole moment balances from the stated axes, absolute centre-of-mass acceleration, and force and moment laws. The direct linear system has cart diagonal $m_{\mathrm{tot}}$, pole diagonals $J_i+m_i r_i^2$, and cart–pole couplings $m_i r_i\cos\theta_i$. The remaining pole–pole entries are zero. The right-hand sides are $f+F_f+\sum_i m_i r_i\dot\theta_i^2\sin\theta_i$ for the cart and $m_i g r_i\sin\theta_i-M_{f,i}$ for each pole.
- Compared the closed forms with a direct numerical solve in 800 cases, covering one, two, three, and six poles, the slender uniform-rod inertia, and general cases with zero or positive body inertia. The largest absolute acceleration discrepancy was about $2.84\times10^{-14}$ in the respective SI units. The independent pivot and track reaction checks agreed to floating-point roundoff. Checked units, damping signs, and the algebraic positivity bounds on the denominators.
- Checked upright and hanging equilibria, the small-tilt response about both, and that a rightward push on an upright pole produces negative angular acceleration. For a right-horizontal pole released from rest under gravity, verified $\ddot x=0$ and $\ddot\theta=3g/(4r)$ for a uniform rod and $g/r$ for a point mass. The horizontal-pole calculations remain finite.
- Traced the single-pole, multiple-pole, and optional routes in the working HTML. All 41 internal fragment links resolved, with no duplicate IDs or missing image assets. Rendered and inspected the four schematic SVGs and inspected both plot images. Full-page browser layout and print were outside this pass.
- Checked the algebra in [Appendix C](../../public/research/cart-pole/cart-pole-equations.html#appendixC), including the separate body and pivot inertia and the frictionless reduction. Cannon’s p. 705 was unavailable for fresh transcription verification. The earlier check and source location are recorded in [sources.md](../sources.md).

### Numerical reproduction

- Independent runs used double precision and (48)–(49) with $m_c=1$ kg, $m=0.1$ kg, $r=0.5$ m, $g=9.8$ m/s², $b_c=0.1$ N s/m, and $b_p=0.001$ N m s/rad. Start from $x=\dot x=\dot\theta=0$ and $\theta=\pi/2$, with $f=0$ throughout. For each integer count $N$, take exactly $N$ steps of $15/N$ seconds using forward Euler, Heun RK2, or classical RK4. Compare the unwrapped angle at 15 seconds against the reference angle. Acceptance is strictly $|e|<0.01$ rad, where $e$ is candidate minus reference.
- The independent RK4 reference at $N=3{,}000{,}000$ was $2.889644908441657$ rad. At $N=1{,}500{,}000$ it was $2.8896449084424614$ rad. The difference was about $8.04\times10^{-13}$ rad. This is an endpoint convergence check.

| Method | Reported passing count | Signed error (rad) | Adjacent coarser count | Signed error (rad) |
| --- | ---: | ---: | ---: | ---: |
| Euler | 1,203,384 | −0.00999999653 | 1,203,383 | −0.01000000485 |
| Heun RK2 | 426 | −0.00978980678 | 425 | −0.01012561831 |
| RK4 | 168 | +0.00969372959 | 167 | +0.01000994168 |

- The local prebuilt `CartPoleConsole.dll` under `D:/home/projects/code/cartpole-physics/main/src/CartPoleConsole/bin/Debug/net10.0/`, run with `dotnet` and `--analyse`, reproduced the three table rows and §6.4’s precision results. The single-versus-double maximum absolute angle differences at $\tau=0.001$ s were approximately $6.81344\times10^{-5}$, $1.03984\times10^{-5}$, and $4.11779\times10^{-5}$ rad for Euler, Heun, and RK4 respectively. The signed final differences were approximately $-5.63873\times10^{-5}$, $+4.14422\times10^{-6}$, and $+3.50004\times10^{-5}$ rad. The coarser Euler sweep and the energy check used the independent implementation. [Supporting C# repository](https://github.com/colgreen/cartpole-physics)
- For the single pole, compute total mechanical energy up to a constant as $E=\tfrac12(m_c+m)\dot x^2+mr\cos\theta\,\dot x\dot\theta+\tfrac12(J+mr^2)\dot\theta^2+mgr\cos\theta$, with $J=mr^2/3$ for Table 4. The continuous power balance is $\dot E=f\dot x-b_c\dot x^2-b_p\dot\theta^2$. The general balance with a sum of pivot losses also agreed to floating-point roundoff across the mechanics samples.

## Resume

Read [the summary](../summary.md), [the map](../map.md), and this plan. Check the current revision and worktree. Start by discussing finding 1 and agreeing on what Table 5 should claim. Follow the order above, discussing and verifying each proposed change before moving on. Record the outcome for each finding here.
