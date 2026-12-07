# Cart-pole derivation review for a sixth-form maths reader

## Overall assessment

A student can get from the physical model to a working simulation. The most effective passage is the opening of §3. It names the two unknown accelerations, explains why the hinge force disappears from two different balances, and gives the reader a reason to calculate the acceleration of G. Equations (12) and (18) deliver those balances. Solving for the cart acceleration first in §3.6 pays off again in §3.8, where every pole shares that one acceleration. Sections 4 and 5 make the choices of rod inertia and damping explicit. Section 6.3 gives enough information to implement both the state derivative and the updates. The reading routes let a student follow one pole through this sequence while leaving the friction comparisons and historical appendices for later.

I found no error in the recommended equations (48)–(51) for the stated model. Figures 2 and 3 support the force and moment balances, including the signs of the forces at the illustrated instant. The main difficulty in the mechanics is that the same subscript takes on two meanings as the reader moves from moments about G to moments about P. The most consequential implementation ambiguity is what happens to a prescribed force between samples. The six findings below are ordered by their likely effect on a first derivation or implementation.

## Prioritized findings

### 1. Specify which applied force the integrator is solving for

**Resolved 7 December 2026.** Section 6.3 now gives the force argument at each Heun and RK4 stage for a prescribed continuous force and for a held controller command. Checking the published stage arguments and weights gave 0.5 N s for the continuous ramp at both step counts, and 0.45 and 0.475 N s for the held samples. With a controller applying +1 N for 20 ms and then −1 N for 20 ms, both methods gave cumulative impulses of 0.02 N s at the switch and zero at 40 ms with either 10 ms or 20 ms steps.

**High · §§2, 5.2–5.3, 6.1 and 6.3.** Section 5 accepts an instantaneous input $f(t)$. Section 6.3 tells the reader to hold $f_n$ fixed for every stage, including when the input is prescribed. This works for the companion simulator’s held command. A student who supplies a continuously varying force this way will simulate a staircase approximation. Its error can dominate the fourth-order accuracy described in §6.1.

**Correction.** Introduce the held-force assumption immediately before the stage formulas. Keep the controller example. Add one sentence for a known continuous force. Heun samples it at the start and end of the step, and classical RK4 samples it at the start, midpoint, midpoint and end. A controller that issues a held command keeps the same value through those stages up to its next update.

**Verify.** Turn off damping and prescribe a ramp from 0 to 1 N over one second. The horizontal external impulse is the area under the ramp, 0.5 N s. Ten equal steps holding each left-end value deliver exactly 0.45 N s, and twenty deliver 0.475 N s. For the continuous ramp the RK stage weights integrate the applied force to 0.5 N s in both cases. This tests the input convention independently of the pole’s motion.

### 2. Give the moment centre one consistent meaning in the notation

**Resolved 7 December 2026.** Section 3.5 names the moment about P of the inertial force at G as $M_P(\mathbf F_G^i)$. Its comparison table shows the same force has zero moment about G. Equations (13), (14) and (17), the friction balance in §3.7.3 and Appendix A use the new label. The Figure 3 arrow geometry gives a positive moment about P and zero about G. Substituting the force components from (10)–(11) into (13) reproduced (14) in 90 numerical cases to within $1.2\times10^{-16}$ N m. In the upright cases (13) reduced to $-r(\mathbf F_G^i)_x$.

**High · §2.1, Figure 3, §3.5 (13)–(18) and Appendix A.** In $\sum M_G^{\mathrm{ext}}$, G identifies the point *about which* moments are taken. In $M_G$, G identifies *where the inertial force acts*, and the moment is taken about P. Section 3.5 explains the change and its comparison table is correct. A reader who carries the first meaning into (17) can nevertheless discard $M_G$ because the force passes through G. That removes the cart-acceleration term from the pole equation.

**Correction.** Use an explicit label such as $M_P(\mathbf F_G^i)$ for this term in the comparison table, the ensuing derivation and Appendix A. Keep Figure 3 and reuse its two moment centres. The drawing already contains the geometry needed to read the new label.

**Verify.** Ask a reader to identify the moment centre and draw the lever arm for that force in (13). About G its moment is zero. About P both its upward and leftward components in Figure 3 turn anticlockwise. With the pole upright, (13) must reduce to $-r(\mathbf F_G^i)_x$. These checks distinguish the two meanings without relying on the subscript explanation.

### 3. State what the total track reaction establishes

**Resolved 7 December 2026.** The note beside (22) uses two wheels to show how one wheel can unload while the total track reaction stays positive. The multiple-pole note links to the example, and §5.1 identifies the additional cart moment balance needed for individual wheel loads. With the contacts 0.40 m apart, the example gives $R_L+R_R=10$ N and $0.20\,\mathrm{m}\,(R_R-R_L)=M$, where $M$ is the required anticlockwise support moment. At $M=2$ N m the left and right loads are 0 and 10 N. At $M=2.4$ N m the required loads would be −1 and 11 N, which support from below cannot supply.

**Medium · §2, Figure 2, §3.7.1 (22), §3.8 “Track Contact” and §5.1.** Figure 2 correctly labels the arrow under one wheel as the *total* support force. The contact checks correctly explain what a negative total means. A student applying §5.1 to an unguided two-wheel cart could still take a positive total as proof that both wheels remain loaded. The model prescribes a fixed cart orientation and computes only the sum of the support reactions.

**Correction.** Put the limit of the check next to (22) and carry it into the multiple-pole contact note. A nonnegative total is necessary for support from below. Establishing that each wheel stays loaded would also require the distribution of reactions from a cart moment balance and the support geometry.

**Verify.** Place two supports 0.40 m apart with a total reaction of 10 N. If the required support moment about their midpoint is 2 N m, one support supplies all 10 N and the other is just unloaded. A larger required moment would demand a downward reaction at one support even though the total is still positive.

### 4. Introduce the balance symbols alongside the first force diagrams

**Resolved 7 December 2026.** Section 2.1 introduces the track and hinge reactions beside Figure 2, with a key for the straight solid and dashed arrows. The definition of $J$, including its axis and units, accompanies the moment law. The discussion immediately above Figure 3 uses the solid arrows to find G's acceleration, and the caption explains the moment signs. Checked the reading order and the SVG arrows using right and up as positive. The Figure 2 hinge pair has components proportional to $(46,18)$ and $(-46,-18)$. In Figure 3 the hinge force and weight sum to $(46,-46)$ on the drawing scale, opposite to the dashed arrow $(-46,46)$. All 59 internal links resolve and all 121 displayed expressions match the previous revision.

**Medium · §2 Table 1 and §2.1 Figures 2–3.** Table 1 works well for reading Figure 1, particularly $r=L/2$, the angle landmarks and the dot notation. It also asks the reader to interpret $\mathbf N_P$, $\mathbf F_G^i$ and $M_{\mathrm{body}}$ before seeing an isolated pole or learning why an inertial term is drawn. Section 2.1 then refers to the figures across several paragraphs before displaying them. On the first pass the student has to look ahead to match the arrows, then back to follow the argument.

**Correction.** Keep the geometry, motion and sign conventions with Figure 1. Introduce the reaction and inertial quantities at their existing explanations in §2.1. Bring Figure 2 next to the combined-force discussion, with a short solid/dashed arrow key there. Keep Figure 3 beside the explanation of the pole’s force and moment signs.

**Verify.** Read §§2–2.1 in order with the appendices closed. At Figure 2 the reader should be able to point to the two hinge arrows that cancel. At Figure 3 they should be able to use the two solid force arrows to predict G’s acceleration down and right, then supply the dashed arrow up and left. This checks whether the placement teaches the distinction between an applied force and the term $-m\mathbf a_G$.

### 5. Reconcile the two descriptions of the horizontal hinge load

**Resolved 7 December 2026.** Section 3.8 now connects (36) to (28) through Newton's third law, then explains the cancellation of the hinge pair before (37). With one pole and no friction, substituting $(\mathbf N_P)_x=\tilde F_1$ in the cart-only balance $m_c\ddot x=f+(\mathbf N_P)_x$ gives (37) directly. On the common arrow scale of Figures 2–3, the cart-only calculation gives $106-46=60$ and the combined balance gives $106-60-46=0$. Vertically, (29) gives $46-64=-18$ for the pole-on-cart force, consistent with the downward component of the hinge arrow.

**Medium · §3.7.2 (28)–(29), §3.8 (36)–(37) and Figures 2–3.** Equation (28) equates the horizontal pole-on-cart reaction to the horizontal inertial-force component. The introduction to (36) distinguishes that inertial term from the physical contact force. Both statements are correct. A reader taking the optional friction route can reasonably wonder how both can hold, or put both quantities into (37).

**Correction.** After (36), explain the equality in one sentence. The hinge supplies the pole’s only real horizontal force in this model, so the opposite force on the cart has horizontal component $-m_i\ddot x_{G_i}=\tilde F_i$. In the combined balance the hinge pair has already cancelled, so (37) includes each pole’s inertial term once.

**Verify.** For one pole write the cart-only horizontal equation $m_c\ddot x=f+(\mathbf N_P)_x$ with friction off. Substituting (28) must recover (37) with $N=1$. Equation (29) provides a useful cross-check on the reasoning because weight also enters the vertical component.

### 6. Carry one recommended integrator through to a new state

**Lower · §6.2 Table 4 and §6.3 worked Euler step, acceleration checks and Heun update.** The existing examples catch sign errors and a mistaken update order. The only complete numerical timestep uses Euler, while the paper recommends Heun or RK4. A student can pass every acceleration check and still reuse the first derivative at the second Heun stage.

**Correction.** Give the trial angular velocity and the final state for one Heun step from the horizontal release in Table 4. This connects the accuracy experiment to the implementation and exercises the shortest recommended method.

**Verify.** With $f=0$ and a 0.01 s step, the initial angular acceleration is $+14.7$ rad/s². The Euler trial has angular velocity $0.147$ rad/s. Re-evaluating at that trial gives $\ddot\theta=14.69559$ rad/s². The completed Heun step has $x=0$, $\dot x\approx 4.91114\times10^{-6}$ m/s, $\theta=\pi/2+0.000735$ rad and $\dot\theta=0.14697795$ rad/s, up to round-off. Reusing the first derivative leaves the angle at $\pi/2$.

## Review basis and checks performed

- Reviewed the [working-tree article](../../public/research/cart-pole/cart-pole-equations.html) on 7 December 2026, including the two-pole example present beyond HEAD b1e937b. The article’s Git blob was c5d44b68de59b9857c5a30b6fd9705e9844c81aa. The reader assessment assumes basic algebra, calculus, trigonometry and summation. The suggested reader checks are proposed exercises.
- Traced both reading routes and checked all 58 local fragment links. Inspected the geometry and labels in the four SVG diagrams and viewed both numerical plots. Using right/up coordinates, Figure 3’s straight force arrows have components proportional to $(46,18)$, $(0,-64)$ and $(-46,46)$, which sum to zero. About P the weight gives a negative moment and the dashed force a positive one. About G the hinge force gives a positive moment.
- Evaluated (50)–(51) for 360 states with one, two or three poles, including upright, horizontal and downward positions. Substitution into the original damped horizontal and pole moment balances gave maximum absolute residuals below $2\times10^{-15}$ N and $10^{-15}$ N m respectively. The one-pole results agreed with (48)–(49). Reproduced the upright, moving-pole and two-pole checks in §6.3 and calculated the Heun checkpoint above.
- Independently integrated the Table 4 case at the three Table 5 step counts. The maximum sampled angle differences from a linearly interpolated 1 ms RK4 reference were 0.00969373 rad for RK4, 0.00999880 rad for Heun and 0.00999999646 rad for Euler, in agreement with the table.
