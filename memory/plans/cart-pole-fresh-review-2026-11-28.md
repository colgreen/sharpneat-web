# Cart-pole article follow-up plan

## Review baseline

- Reviewed on 2026-11-28 at `7962b37c2e38f36eb746046e79455d6accbb71bb` on `task/cart-pole-derivation-review`. The worktree was clean at the start and end of the review.
- Article under review is [Equations of Motion for the Cart and Pole Control Task](../../public/research/cart-pole/cart-pole-equations.html). The reviewer read the memory summary and map, worked through the article in reading order, and recorded an initial assessment before opening the detailed [earlier review records](../cart-pole-equations.md).
- Assume a motivated sixth-form maths student who knows basic algebra, calculus, trigonometry, and summation notation and has little prior mechanics.
- The sequence from model and geometry to balances, uniform-pole specialization, and cart-first evaluation is sound. The checks found no error in recommended equations (48)–(51). The main teaching bottleneck is the step from identifying forces to taking moments about the moving pivot. The highest-priority finding concerns the interpretation of Table 5.
- The review opened seven items for discussion. Each focused change was reviewed against its verification criteria. The existing symbols, sign conventions, and equation numbers were retained.

## Findings in execution order

Finding numbers refer to the original review. Verify findings 1 and 5 in the same numerical rerun because both concern the §6.2 experiment. Clarify the relative and absolute acceleration before connecting Figure 3 to the pivot moment balance. Then update the integration recipe and walk the main reading routes through it. Finish with the optional friction and historical material.

### Finding 1 (high) — Measure pole-angle error throughout the simulation

**Where and why.** [§6.2, Table 5](../../public/research/cart-pole/cart-pole-equations.html#integration) asks how large the timestep can be. The implementation expands a bracket until a candidate passes, then uses binary search. The table values reproduce, but for Euler the endpoint error passes at much coarser timesteps too. The ratios compare the three reported values and should be described in that scope.

**Evidence already checked.** At 1,613 Euler steps, $\tau=15/1613\approx0.00929944$ s and $\theta(15)\approx2.88743721028$ rad. The signed endpoint error is about $-0.002208$ rad, inside the strict $0.01$ rad tolerance. This timestep is about 746 times the reported Euler timestep. Against RK4 with 128 substeps per Euler step, the maximum absolute angle difference on the Euler grid is about $3.466$ rad, near $t=9.309$ s. A scan of every Euler count from 1 through 10,000 found passing counts at 1,613, 2,146–2,147, and 4,103–4,116. A separate check of every coarser integer count for Heun and RK4 found no earlier pass for either of those two methods in this experiment. The review did not exhaustively map the Euler acceptance region at finer timesteps.

**Original endpoint rerun.** An independent double-precision rerun of (48)–(49) reproduced the three adjacent pass/fail pairs and all Euler passes from 1 through 10,000 steps. RK4 references using 64 or 128 substeps per Euler step gave the same maximum angle difference and time to the reported precision for the 1,613-step example. At 15 s that Euler pole is moving in the opposite direction from the reference ($\dot\theta=-7.536$ rad/s versus $+4.258$ rad/s). Its energy has risen by 0.41191 J while the reference has lost 0.19167 J. Its swings grow wider and take progressively longer. The signed final-angle error changes from $+0.02508$ rad at 1,612 steps to $-0.00221$ at 1,613 and $-0.02934$ at 1,614.

**Revised purpose.** The user clarified that the experiment is meant to determine when the methods start to deviate during the run. The revised test measures the maximum absolute unwrapped pole-angle difference at the end of each candidate step over the 15-second run. It keeps the reference method, model, duration, and strict 0.01 rad tolerance. The article describes the revised test and its results. The 1,613-step example remains part of the review evidence.

**Fixed reference and comparison times.** The January 2020 article (`60ea4c6`) records the visual RK4 agreement at 0.001, 0.005, and 0.01 s and uses 0.001 s in its Euler–RK4 figure. It asks where the methods begin to depart from the reference path, although the table reports only the error at 15 s. The January text gives no exact reference timestep for that table. Use the 0.001 s RK4 run from the figure as the fixed reference. Against RK4 integrated at 5 microseconds, the three plotted timesteps differ by at most $7.34\times10^{-11}$, $3.97\times10^{-8}$, and $5.04\times10^{-7}$ rad, respectively, at shared step times. Compare only at the candidate step ends. Use linear interpolation between saved RK4 angles to obtain the reference at off-grid times. At 1,613 Euler steps, the first sampled failure occurs at 0.148791 s and the maximum difference is 3.46563893 rad at 9.308741 s.

**Trajectory rerun.** Double the integer step count $N$ until a trial passes and bisect to adjacent passing and failing counts, using $\tau=15/N$. The initial brackets were 128–256 for RK4, 1,024–2,048 for Heun, and 1,048,576–2,097,152 for Euler.

| Method | Passing steps | Timestep (s) | Max. absolute error (rad) | Adjacent coarser steps | Max. absolute error (rad) |
| --- | ---: | ---: | ---: | ---: | ---: |
| Euler | 1,203,384 | 0.0000124648491 | 0.00999999646 | 1,203,383 | 0.01000000478 |
| Heun RK2 | 1,053 | 0.0142450142 | 0.00999880005 | 1,052 | 0.01001151334 |
| RK4 | 168 | 0.0892857143 | 0.00969372966 | 167 | 0.01000994175 |

- Independently checked all three adjacent pass/fail pairs by calculating each off-grid reference angle with a short RK4 step from the preceding saved state. All six decisions matched the linear interpolation. Every coarser Heun and RK4 count failed, as did every Euler count from 1 through 10,000. Euler counts between that sweep and the search bracket were not exhaustively scanned.
- An earlier check reconstructed both curves between steps with cubic Hermite interpolation and measured on a 5-microsecond grid. It gave the same Euler and RK4 results and required one extra Heun step. The 1,053-step Heun run reached 0.01000241 rad briefly between steps under that reconstruction. The article now uses the simpler stepwise comparison and states exactly when it checks the angle.
- Item 1 is complete. The revised §6.2 question, caption, table, search description, ratios, and conclusion use the same pole-angle metric. The reported Heun timestep is about 1,143 times Euler's and RK4's is 7,163 times Euler's. The references to Table 5 in appendices D and E use the new description. The supporting console's existing `--analyse` command reproduces the former endpoint experiment below.

### Finding 5 (medium) — Match the energy diagnosis to the measured quantity

**Where and why.** [§6.2, Figures 5–6](../../public/research/cart-pole/cart-pole-equations.html#integration) plots angle. A pole-angle peak identifies a moment when the pole’s angular speed is near zero, while the cart may still carry kinetic energy. The full-state rerun confirms energy gain for the two coarser Euler runs.

**Evidence already checked.** The mechanical energy changes from 0 to about $+0.133487$ J at $0.005$ s and $+0.439176$ J at $0.01$ s over the 15-second Euler runs. At $0.001$ s, the net changes are about $-0.135175$ J for Euler and $-0.191671$ J for RK4. Euler at $0.001$ s has some individual steps with increased energy despite the net decrease.

**Proposed change and verification.** Describe the amplitude and phase behaviour visible in the plots. Give the separately computed energy changes if retaining the energy diagnosis. Recompute $E$ from each complete simulated state using the expression below, then check the sign and size of the changes against the continuous power balance.

**Numerical and plot checks.** Recomputed the energy changes from the full simulated states and reproduced all four values above. The chain-rule derivative of $E$ agreed with $-b_c\dot x^2-b_p\dot\theta^2$ within $1.6\times10^{-15}$ W at the sampled states. A trapezoidal sum of this dissipated power along the RK4 run predicted a loss of 0.191671362 J, within $4.1\times10^{-9}$ J of the measured loss. The same sum was negative along all Euler runs. In Figure 5, the peaks rise at 0.005 s and 0.01 s and their timing moves away from the 0.001 s run. In Figure 6, both sets of peaks fall, and the Euler peaks lag farther behind the RK4 peaks on each swing, from 0.001 s at the first peak to 0.168 s at the eighth.

**Complete.** Figure 5's discussion describes the visible changes in swing size and timing and reports the two measured energy gains, +0.13 J and +0.44 J. The text attributes them to the simulated cart and pole's kinetic and gravitational potential energies and explains the numerical gain in terms of the unforced, dissipative model. Figure 6's discussion and alternative text describe the falling peaks and the increasing Euler lag. The two smaller-timestep energy changes and the energy expression are recorded here for verification.

### Finding 4 (medium) — Keep the centripetal explanation in the pivot-relative frame

**Where and why.** In [§§3.1–3.2](../../public/research/cart-pole/cart-pole-equations.html#derivation), equations (5)–(6) give motion of G relative to P. The adjacent $F_c=mr\omega^2$ aside can be read as the radial component of the actual resultant force even when the pivot accelerates.

**Proposed change and verification.** Describe the inward relative acceleration as $r\dot\theta^2$. Introduce the force interpretation after adding the pivot acceleration in (7)–(8). Check the horizontal, instantaneously stationary pole with a nonzero rightward cart force. The relative radial term vanishes and the absolute radial component includes the cart acceleration along PG. This limit was checked in the review.

**Verification and article revision.** Projecting (7)–(8) onto the outward direction along PG gives $\ddot x\sin\theta-r\dot\theta^2$. The terms proportional to $\ddot\theta$ cancel. With the pole pointing right and both velocities zero, (48)–(49) give $\ddot x=0.90909$ m/s² for a 1 N push and the Table 4 masses. The relative radial acceleration is zero, while the track-relative radial acceleration is 0.90909 m/s² outward. Section 3.1 now describes the inward relative acceleration and its magnitude. After (7)–(8), the article explains that Newton's second law uses the track-relative acceleration and that the cart acceleration can contribute along PG. The familiar inward force component $mr\dot\theta^2$ follows when the cart acceleration has zero component along PG.

**Complete.** The user approved the final wording. The brief centripetal explanation relates the inward acceleration to the circular path. The tangential explanation shows how it changes the speed along the path and uses the initial downward motion of a horizontal pole as an example. For the uniform pole at release, (5) gives zero horizontal relative acceleration and (6) gives a downward relative acceleration of $3g/4$.

### Finding 3 (medium) — Connect Figure 3 to the moments about P

**Where and why.** [Figures 2–3](../../public/research/cart-pole/cart-pole-equations.html#combinedForces) show the combined and isolated systems. Figure 3’s caption correctly uses the hinge force’s moment about G to establish the direction of angular acceleration and $M_i$. The derivation in §3.5 changes the moment centre to P. A beginner has to connect those two readings while keeping clockwise-positive angle and anticlockwise-positive moment straight.

**Evidence already checked.** The rendered Figure 3 shows the hinge force acting through P, the weight producing a clockwise moment about P, the pictured inertial force producing an anticlockwise moment about P, and the pictured body inertial moment pointing clockwise. The isolated-pole caption gives an example direction for $M_i$.

**Proposed change and verification.** Add a brief walk through those four terms about P near the figure or at the start of §3.5. Trace the force lines of action on the rendered diagram and check the signs against (13)–(17). Confirm that a reader can explain how the same hinge force has a moment about G and zero moment about P.

**Complete.** The approved opening of §3.5 explains that the cart's force on the pole acts at P and that its line of action passes below G in Figure 3. It uses a short list to identify the three remaining moments about P and explains the body inertial arrow in place. The lead-in to the calculation introduces $M_G$ by name as the moment of the inertial force about P. Checked the SVG arrow directions against $r_xF_y-r_yF_x$ and equations (13)–(17). About G, the cart's force has an anticlockwise moment. About P, the weight moment is clockwise and the inertial-force moment is anticlockwise. The body inertial moment remains clockwise about either point, consistent with $M_i=J\ddot\theta$ for anticlockwise angular acceleration.

### Finding 2 (medium) — Carry the applied force into the integration recipe

**Where and why.** The [reading routes](../../public/research/cart-pole/cart-pole-equations.html), [§§5.2–5.3](../../public/research/cart-pole/cart-pole-equations.html#recommended), and [§6.3](../../public/research/cart-pole/cart-pole-equations.html#integration) provide a clear cart-first, same-state update. The Euler steps omit obtaining $f(t_n)$, the RK paragraph leaves force handling across stages implicit, and the multiple-pole route ends at §5.3. A reader implementing a varying or controlled force has to infer how it enters the loop.

**Complete.** Both reading routes and the ends of §§5.2–5.3 link directly to [§6.3](../../public/research/cart-pole/cart-pole-equations.html#integrationProcedure). The Euler recipe obtains the applied force at $t_n$ from the prescribed input or from a feedback controller using the saved state, then evaluates the cart acceleration. The RK paragraph specifies the force at each stage using the stage time and trial state as needed. A force set by a controller and held for the full timestep is reused at every stage, as in the accompanying C# implementation. The cart-first sequence applies within every stage.

**Verification.** With the Table 4 parameters, start upright and at rest with $f=1$ N and $\tau=0.01$ s. This keeps the cart-to-pole coupling active through $\cos\theta=1$. Forward Euler keeps $x$ and $\theta$ at zero and gives $\dot x\approx0.00975610$ m/s and $\dot\theta\approx-0.01463415$ rad/s. Equations (48)–(49) and (50)–(51) with one pole give the same update. A force ramp from 1 N to 2 N over the step gives stage forces $(1,2)$ N for Heun and $(1,1.5,1.5,2)$ N for RK4. A held 1 N force gives 1 N at every stage. A force that also depends on cart velocity gives different values at the two RK4 midpoint stages because they use different trial states. All 43 internal links resolve.

### Finding 6 (low) — Describe the reduction in track load at upright precisely

**Where and why.** The note following [(22) in §3.7.1](../../public/research/cart-pole/cart-pole-equations.html#cartFrictionModels) describes the upright pole as pulling up on the cart. Equations (22) and (29) give $(\mathbf N_P)_y=m(r\dot\theta^2-g)$ at upright. The speed term always reduces the track load relative to its static value. The net vertical hinge force is downward at low speeds.

**Proposed change and verification.** Describe the load reduction and reserve “pulls upward” for $r\dot\theta^2>g$. Substitute zero speed and speeds on either side of the threshold into (22) and (29), within the model’s contact regime. The vertical and hinge force balances were independently checked during the review.

**Complete.** The note substitutes $\theta=0$ in (22) and compares the upright track reaction $N_c=m_{\mathrm{tot}}g-mr\dot\theta^2$ with the cart's own weight $m_cg$ to explain the vertical force from the pole. At $r\dot\theta^2/g=0$, $0.5$, $1$, and $1.5$ with the Table 4 parameters, (22) gives track reactions of 10.78, 10.29, 9.80, and 9.31 N. Equation (29) independently gives pole-on-cart vertical forces of −0.98, −0.49, 0, and +0.49 N. All four points retain track contact and satisfy $N_c+(\mathbf N_P)_y=m_cg$.

### Finding 7 (low) — Make the inferences in the historical mappings explicit

**Where and why.** The [Barto](../../public/research/cart-pole/cart-pole-equations.html#appendixD) and [Wieland](../../public/research/cart-pole/cart-pole-equations.html#appendixE) mapping tables present friction units under “source symbol and value.” The originals print the coefficient values without units. Both sources give $l$ as half the pole length. The equations imply pivot inertia consistent with the slender uniform rod. Wieland’s table describes angle measured from vertical. The direction of the cart-coupling term in (10) implies the clockwise-positive mapping for the local axes.

**Evidence already checked.** Compared the published displays, values, and integrator descriptions with primary-source scans. Barto’s Figure 1 shows the clockwise direction from upright, and its printed negative $g$ conflicts with the gravity term in its pole equation. Wieland’s negative $g$ maps consistently to the local positive magnitude. Both source forms agree algebraically with the local uniform-pole equations after applying the appropriate gravity and friction mappings. [Barto et al., pp. 838 and 845–846](https://doi.org/10.1109/TSMC.1983.6313077), [Wieland, pp. 100–101](https://citeseerx.ist.psu.edu/document?doi=8d49ac0ec35b434747118f045d4098f822b92aa1&repid=rep1&type=pdf)

**Reassessment, 2026-11-30.** Barto, Sutton, and Anderson's retrospective resolves the gravity-sign question. On p. 44, note 4, they identify the sign in the published 1983 appendix as an error and say their simulations used the correct sign. Cite that statement in Appendix D in place of the current open question. Keep the original printed $-9.8\,\mathrm{m/s^2}$ in the source-value column and explain the positive value used with the printed equation. [Retrospective DOI](https://doi.org/10.1109/TSMC.2020.3041775), [full text](https://www.researchgate.net/publication/347961996_Looking_Back_on_the_Actor-Critic_Architecture)

**Revised scope for agreement.** Put the bare friction coefficient values in the source columns and the inferred units in the interpretation. The cart coefficient multiplies a dimensionless sign function in a force term, so its unit is N. Multiplying the pivot coefficient by angular velocity produces a moment, so its unit is N m s/rad. Both sources explicitly call $l$ the half-length. Barto's equations also use $l$ as the distance to the mass centre and imply a pivot inertia equivalent to that of a uniform rod. Wieland explicitly assumes evenly distributed mass for the linearized single-pole derivation on p. 96. The nonlinear appendix uses the same inertia factor. Appendix E should cite the linearized assumption and the corresponding factor in the nonlinear equations. Wieland's Figure 1 shows the angle from upright, and the sign of the coupling in (10) establishes its clockwise-positive mapping for the local axes. [Barto et al., pp. 838 and 845–846](https://www.derongliu.org/adp/adp-cdrom/refs/barto19830834.pdf#page=12), [Wieland, pp. 91, 96, 100–101](https://citeseerx.ist.psu.edu/document?doi=8d49ac0ec35b434747118f045d4098f822b92aa1&repid=rep1&type=pdf)

**Checks.** At a $+0.05$ rad tilt from upright with zero velocities and applied force, Barto's printed negative $g$ gives $\ddot\theta\approx-0.7883$ rad/s². Correcting the sign gives $+0.7883$ rad/s², which matches Wieland with his signed $g_W=-g$. Wieland's equation (10) gives $\ddot\theta=-1.5$ rad/s² for an upright, instantaneously stationary 1 m pole with a rightward cart acceleration of 1 m/s². The source forms reproduced (44)–(45) with the same friction laws in 135 cases to within $5.4\times10^{-15}$ in the respective SI units.

**Appendix D complete.** The work is split by appendix at the user's direction. The approved Appendix D changes distinguish Barto's printed values from the inferred friction units and inertia and cite the authors' retrospective on the gravity sign as reference [7]. Appendix E follows as a separate edit.

**Appendix E complete.** The approved mapping table gives the printed friction values and places the inferred units in the interpretation column. The angle explanation connects Figure 1's upright reference with the sign of (Wieland 10) under rightward cart acceleration. The inertia discussion explains the frictionless, small-angle and small-velocity approximation in Wieland's section 4.1 and identifies the same inertia in the full pole equation. Equation (E2) retains the arrangement of (44), making the substitution $g_W=-g$ easy to check.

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

- The local prebuilt `CartPoleConsole.dll` under `D:/home/projects/code/cartpole-physics/main/src/CartPoleConsole/bin/Debug/net10.0/`, run with `dotnet` and `--analyse`, reproduced the endpoint table rows from the review baseline and §6.4’s precision results. The single-versus-double maximum absolute angle differences at $\tau=0.001$ s were approximately $6.81344\times10^{-5}$, $1.03984\times10^{-5}$, and $4.11779\times10^{-5}$ rad for Euler, Heun, and RK4 respectively. The signed final differences were approximately $-5.63873\times10^{-5}$, $+4.14422\times10^{-6}$, and $+3.50004\times10^{-5}$ rad. The revised trajectory search, the coarser Euler sweep, and the energy check used the independent implementation. [Supporting C# repository](https://github.com/colgreen/cartpole-physics)
- For the single pole, compute total mechanical energy up to a constant as $E=\tfrac12(m_c+m)\dot x^2+mr\cos\theta\,\dot x\dot\theta+\tfrac12(J+mr^2)\dot\theta^2+mgr\cos\theta$, with $J=mr^2/3$ for Table 4. The continuous power balance is $\dot E=f\dot x-b_c\dot x^2-b_p\dot\theta^2$. The general balance with a sum of pivot losses also agreed to floating-point roundoff across the mechanics samples.

## Closeout

All seven findings are complete. This plan records the review baseline, the approved changes, and the verification results.
