# Cart-Pole Top-Down Review Plan

## Overall assessment

The single-pole route gives a motivated sixth-form maths student a workable sequence from the physical model through the two balances to the cart-first equations and integration. Figure 2 shows why the hinge forces cancel in the combined balance. Figure 4 shows why separate poles share one cart acceleration and each have their own angular acceleration. The hardest transition is using Figure 3 first for moments about the centre of mass G and then for moments about the moving pivot P. The recommended equations (48)–(51) passed independent checks for the ideal model.

## Review baseline and status

- Reviewed on 2026-12-06 at worktree revision `9b15aa8`, with the article last changed in `9aa2526`. The worktree was clean during the review. The assessment was formed before consulting the detailed records of earlier reviews. [Reviewed article](../../public/research/cart-pole/cart-pole-equations.html)
- Assume basic algebra, calculus, trigonometry, and summation notation, with little prior mechanics. Preserve the clockwise-positive angular coordinate, anticlockwise-positive moments, and cart-first evaluation sequence.
- All seven findings are complete.

## Findings in work order

### Finding 1. State the wheel-inertia assumption in the recommended model

**Location and consequence.** Table 1 includes wheel mass in $m_c$. The discussion of (26-R) in §3.7.1 explains that changing a wheel's spin requires an additional horizontal rim force. A reader implementing (48) or (50) has to infer whether those equations account for that contribution. [Table 1](../../public/research/cart-pole/cart-pole-equations.html#physicalModel) · [§3.7.1](../../public/research/cart-pole/cart-pole-equations.html#cartFrictionModels) · [§5.1](../../public/research/cart-pole/cart-pole-equations.html#assumptions)

**Proposed correction.** Say in §5.1 that the recommended model includes the wheels' translating mass and neglects their spin inertia.

**Resolution (2026-12-06).** Section 5.1 now states that the cart mass includes the wheels and that the recommended equations neglect their rotational inertia about the axles.

**Verification.** With zero bearing damping, a passive rolling wheel with finite spin inertia still needs a rim force of $-I_w\ddot x/r_w^2$. The force vanishes at constant speed. Including this term in the horizontal balance would add $I_w/r_w^2$ per wheel to the denominator of (48) or (50). The stated assumption accounts for its absence from both equations.

### Finding 2. Explain the coordinates relative to P before equations (1) and (2)

**Location and consequence.** Figure 1 shows both the fixed XY directions and the rotating RT frame. The subscript in $x_{G|P}$ and $y_{G|P}$ can leave a reader unsure which axes follow P. This distinction also matters when the derivation adds the pivot acceleration in (7) and (8). [Figure 1](../../public/research/cart-pole/cart-pole-equations.html#physicalModel) · [§§3.1–3.2](../../public/research/cart-pole/cart-pole-equations.html#derivation)

**Proposed correction.** Define $x_{G|P}=x_G-x_P$ and $y_{G|P}=y_G-y_P$ before (1) and (2). Explain that the origin follows P and the measurement directions stay horizontal and vertical.

**Resolution (2026-12-06).** Section 3.1 defines $x_{G/P}$ and $y_{G/P}$ before (1) and (2), with the origin at P and the measurement directions parallel to the fixed XY axes. Section 3.2 shows how these definitions give the acceleration sums. The subscripts follow the $A/B$ convention for relative position vectors, as used in the university dynamics notes checked on 2026-12-06. [MIT OpenCourseWare, Lecture 7, p. 2](https://ocw.mit.edu/courses/16-07-dynamics-fall-2009/2d73fa40b6226120aa190632c1c18a1d_MIT16_07F09_Lec07.pdf#page=2)

**Verification.** Translating the cart at a fixed pole angle changes $x_G$ and $x_P$ by the same amount, leaving both offsets constant. Differentiating $x_G=x_P+x_{G/P}$ and $y_G=y_P+y_{G/P}$ twice gives the sums used in (7) and (8), with $\ddot x_P=\ddot x$ and $\ddot y_P=0$.

### Finding 3. State the clearance assumed in the downward swing

**Location and consequence.** Figure 1 shows a hinge above a solid cart and track. In §6.2 the pole swings through the downward vertical, which can look obstructed in the side view. A reader may also take the vertical reaction check in (22) as evidence that the depicted apparatus can make the swing. [§2 and Figure 1](../../public/research/cart-pole/cart-pole-equations.html#physicalModel) · [Track reaction in §3.7.1](../../public/research/cart-pole/cart-pole-equations.html#trackContact) · [Numerical experiment](../../public/research/cart-pole/cart-pole-equations.html#integration)

**Proposed correction.** State in §2 that the model assumes clearance throughout the simulated motion and omits impacts with the cart, track, and stops. A side-mounted pole gives the reader a physical example.

**Resolution (2026-12-06).** Section 2 states the clearance assumption and gives a side-mounted hinge as an example. The track-contact callout beside (22) points back to that geometric condition.

**Verification.** At $\theta=\pi$, the pole extends straight down from P. An outboard swing plane lets it pass beside the cart and track even when the pole appears to overlap them in the side view. A 0.1 ms RK4 run with the Table 4 inputs reaches the first downward crossing at about 0.479 s. At that instant (22) reduces to $N_c=(m_c+m)g+mr\dot\theta^2$, giving an upward support force of about 12.33 N in the model.

### Finding 4. Explain the pivot-friction sign at its first use on the main route

**Location and consequence.** The routes in §1 can skip §3.7.2 and go straight to §3.7.3. There the rearranged angular balance subtracts $M_f$, before the explanation of the damping sign beside (32) in §5.1. A reader who assumes the moment shares the angular coordinate's sign convention could enter a damping term that reinforces rotation. [§3.7.3 and equation (34)](../../public/research/cart-pole/cart-pole-equations.html#frictionEquations) · [§5.1 and equation (32)](../../public/research/cart-pole/cart-pole-equations.html#assumptions)

**Proposed correction.** Show $M_f$ added to the left-hand side of (17) before rearranging the balance. Remind the reader that a clockwise rotation gives an anticlockwise resisting moment, which is positive in the paper's moment convention.

**Resolution (2026-12-06).** Section 3.7.3 explains why a clockwise rotation gives a positive resisting moment. It shows $+M_f$ in the moment sum before moving the term to the right-hand side.

**Verification.** The route from §1 goes directly to §3.7.3, where the sign explanation precedes (34). Substituting $M_f=b_p\dot\theta$ into (34) gives the direct damping contribution $-b_p\dot\theta/(mr^2+J)$. For $b_p>0$ this contribution is negative for clockwise rotation and positive for anticlockwise rotation.

### Finding 5. State the end-hinge assumption behind the uniform-pole equations

**Location and consequence.** Section 2 and the notation tables use $r=L/2$ for a uniform pole. Section 4 uses that relation to obtain $J=mr^2/3$ and specialize the equations. Uniform mass puts G at the midpoint. The distance from P to that midpoint also depends on where the pole is hinged. A reader with a hinge partway along the pole could use (48)–(51) with the wrong inertia. [§2 and Table 1](../../public/research/cart-pole/cart-pole-equations.html#physicalModel) · [§4](../../public/research/cart-pole/cart-pole-equations.html#uniformPole) · [§5 and Tables 2–3](../../public/research/cart-pole/cart-pole-equations.html#recommended)

**Proposed correction.** Specify a slender uniform rod hinged at one end at the start of §4 and in the recommended assumptions. Qualify the matching statements in §2, Figure 1's caption, and the notation tables. Keep $r=PG$ for the general model.

**Resolution (2026-12-06).** Sections 4 and 5 specify a slender uniform rod hinged at one end. Section 4 links to the general single- and multiple-pole equations for a hinge partway along a rod. Section 2, the notation and experiment tables, and the concluding inertia comparisons qualify the half-length relation and the resulting inertia factors. Figures 1–4 illustrate uniform rods with $G$ or $G_i$ at each pole's midpoint.

**Verification.** A 1 m uniform rod hinged 0.25 m from one end has $r=0.25$ m and $J=mL^2/12$. The inertia about the hinge from direct integration agrees with $J+mr^2$. Moving the hinge to the end gives $r=0.5$ m and makes $J=mr^2/3$. At those end-hinge values, the specialized accelerations matched the general equations in one- and two-pole checks. Checked the five midpoint coordinates and force anchors and inspected rendered copies of all four SVGs.

### Finding 6. Make the Euler checkpoint usable from the advertised route

**Location and consequence.** The worked step in §6.3 refers to Table 4, which the reading route in §1 skips. The upright, stationary example checks acceleration signs and the use of saved velocities, but gravity and both damping terms vanish at that state. [Table 4](../../public/research/cart-pole/cart-pole-equations.html#experimentParameters) · [Worked Euler step](../../public/research/cart-pole/cart-pole-equations.html#eulerExample)

**Proposed correction.** Give the worked example a direct link to Table 4 and add a compact checkpoint for a tilted, moving pole. Keep the upright example for the Euler update.

**Resolution (2026-12-06).** The worked Euler step in §6.3 links directly to Table 4 for the model parameters. A second example uses a tilted, moving pole to check the accelerations with gravity and both damping terms active.

**Verification.** The §5.2 link leads to §6.3, where the examples supply the state and force and link to the parameter values. With $f=1$ N, $\dot x=0.2$ m/s, $\theta=\pi/6$, and $\dot\theta=0.5$ rad/s, equations (48) and (49) give $\ddot x\approx0.640609$ m/s² and $\ddot\theta\approx6.502825$ rad/s². Substituting the unrounded values into the horizontal and angular balances gives residuals below $10^{-12}$ in SI units. The upright Euler calculation also reproduces the displayed next state.

### Finding 7. Explain why the moment balance moves from G to P

**Location and consequence.** Figure 3 first teaches moments about G. Section 3.5 changes the moment centre to the accelerating pivot P. The reader has to piece together why this is useful and which terms change. The unqualified $\sum\mathbf F$ in the pivot-shift argument also puts the burden on the reader to remember that the sum includes the inertial force. [Figure 3](../../public/research/cart-pole/cart-pole-equations.html#poleForces) · [§3.5 and equations (13)–(18)](../../public/research/cart-pole/cart-pole-equations.html#derivation)

**Proposed correction.** At the start of §3.5, connect the two balances. The hinge forces cancel in the combined horizontal balance, and the hinge force on the pole has zero moment about P. In the pivot-shift argument, use the already-defined $\mathbf F_{\mathrm{net},\mathrm{pole}}+\mathbf F_G^i=0$ to show explicitly why the added moments cancel.

**Resolution (2026-12-12).** Section 3.5 connects the cancellation of the hinge forces in (12) to the choice of P for the pole's moment balance. It explains that the two equations can be solved without calculating the hinge force. The shift argument uses $[\overrightarrow{PG}\times(\mathbf F_{\mathrm{net},\mathrm{pole}}+\mathbf F_G^i)]_z=0$ and links to the dynamic-equilibrium force balance in §2.1. Appendix A uses $\sum\mathbf F$ for the ordinary applied forces alone. [Moment and force resultants in Engineering Statics](https://engineeringstatics.org/statically-equivalent-systems.html)

**Verification.** The Figure 3 geometry gives zero weight and inertial-force moments about G and zero hinge-force moment about P. About P, the illustrated weight acts clockwise and the inertial force acts anticlockwise. The clockwise body inertial moment opposes the illustrated anticlockwise angular acceleration. With $\ddot x=9$ m/s² and a tilted, moving pole, solving the Newtonian moment balance about G gives a residual below $10^{-16}$ N·m in (18). Checked the section's fragment links and equation tags (13)–(18).

## Checks completed during review

- Checked (48)–(51) against the combined horizontal force balance, each pole's rotational balance about G, the one-pole reduction, and the expected damping power.
- Reproduced Table 5's passing step counts of 168 for RK4, 1,053 for Heun's method, and 1,203,384 for Euler, along with the adjacent coarser failures. Repeating the six comparisons with a 5 µs RK4 reference preserved the pass and fail outcomes.
- Inspected the SVG geometry and captions. Chrome stopped the local preview because it could not verify the file URL, so the review did not complete a fresh browser-rendering check.

## Resume

The 6 December review is complete. [Project summary](../summary.md) · [Memory map](../map.md)
