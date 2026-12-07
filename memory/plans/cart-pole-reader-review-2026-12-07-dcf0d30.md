# Cart-pole derivation review, 7 December 2026

## Overall assessment

A motivated sixth-form maths student can get from the physical model to a working simulation. The strongest passage is the opening of §3. It asks for two unknown accelerations, then explains why two different views of the apparatus eliminate the unknown hinge force. Figure 2 encloses both bodies, so the hinge forces cancel. Figure 3 isolates the pole, so taking moments about P eliminates the force applied there. That choice gives a reason to calculate G's acceleration in (1)–(11). The component calculation in §3.5 and the comparison of moments about G and P repay the effort of learning the two sign conventions.

The single-pole route lets a reader skip the friction comparisons and multiple-pole algebra. A reader following both models can see where the assumptions of a slender uniform rod and linear damping enter. Sections 5.2–5.3 specify the state, parameter units and order of evaluation, and §6.3 carries the calculation through a timestep. I found no error in (48)–(51). The greatest opportunity is near the beginning, where a student encounters the rearranged laws of motion before getting much practice with their ordinary physical meaning.

The six findings below refer to the [article reviewed at revision dcf0d30](../../public/research/cart-pole/cart-pole-equations.html). Findings 1–5 are complete. Finding 6 remains open.

## Prioritized findings

### 1. Establish what accelerates the pole before introducing the dashed arrows

In §2.1 the paragraph introducing Figure 2 defines an inertial force as minus mass times acceleration. Only after the figure does the text give Newton's second law for the pole. A beginner has to decide which arrows to add to predict G's motion while already looking at arrows whose full sum is zero. “Dynamic equilibrium” can then sound like a prediction that G has zero acceleration.

**Focused correction.** Use the existing Figure 3 observation earlier in §2.1. The hinge pushes up and right, and the weight exceeds the upward component of the hinge force. Their sum points down and right, so that is the direction of G's acceleration relative to the track. Introduce the dashed arrow by moving $m\mathbf a_G$ to the force side of this same equation. The later discussion can concentrate on the moment.

**Verify.** Cover the dashed arrow in Figure 3 and ask the reader to predict both its direction and G's acceleration. Then ask why the hinge force is included for this calculation but disappears from (12). This tests both the meaning of the arrow and the choice of system.

**Completed 7 December 2026.** Section 2.1 now uses the hinge force in Figure 2's inset and the weight at G to infer the acceleration before introducing the inertial force. In Figures 2–3, with right and up positive, the solid pole-force arrows sum to $(46,18)+(0,-64)=(46,-46)$ in drawing units. The dashed arrow is $(-46,46)$. The inset also shows the opposite force on the cart, which cancels the hinge force when forming (12). The force directions and cancellation were checked against the SVG geometry.

### 2. Use the first solved pole equation to explain how the cart can catch a falling pole

Section 2 sets the task of balancing a pole by pushing the cart. At (19), §3.6 immediately substitutes the solved angular acceleration into (12). This is the first place where the reader can see how a horizontal cart acceleration competes with gravity. The upright example in §6.3 supplies the correct negative angular acceleration for a rightward push, but the physical reason for pushing towards a tilt is easy to miss.

**Focused correction.** Pause for one sentence after (19). For a pole tilted a little to the right, gravity tends to tip it farther right. Accelerating the pivot to the right contributes an angular acceleration to the left. Distinguish changing the angular velocity from instantly reversing the pole's motion.

**Verify.** At $\theta=10^\circ$ and $g=9.8\,\mathrm{m/s^2}$, the two terms in (19) cancel when $\ddot x=g\tan\theta\approx1.73\,\mathrm{m/s^2}$. Ask for the sign of $\ddot\theta$ at cart accelerations of 0 and $2\,\mathrm{m/s^2}$. The answers are positive and negative, respectively. This is an instantaneous check on the frictionless model.

**Completed 7 December 2026.** The paragraph after (19) explains why a sufficiently strong rightward acceleration of the pivot slows a pole falling clockwise from near upright. At $10^\circ$, the factor $g\sin\theta-\ddot x\cos\theta$ is $+1.70175\,\mathrm{m/s^2}$ for a stationary pivot and $-0.26786\,\mathrm{m/s^2}$ for a rightward acceleration of $2\,\mathrm{m/s^2}$. It vanishes at $\ddot x\approx1.72800\,\mathrm{m/s^2}$. The remaining factor $mr/(mr^2+J)$ is positive, so these signs are also the signs of the angular acceleration.

### 3. Explain why the whole weight of an extended pole can be drawn at G

Figures 1–3 place one weight arrow at G. Section 2 identifies G as the midpoint for a uniform rod, and §2.1 later calls it the mass-weighted average position. The reader still has to infer why the single arrow gives the correct *moment* in (15), particularly after §3.5 has stressed that distributing the mass along a rod matters for its rotational inertia.

**Focused correction.** Beside Figure 3 or (15), connect the arrow to the uniform-gravity assumption in §2. Every part of the rod is pulled down. Adding the moments of those pulls multiplies the total weight by G's horizontal offset from P, with a clockwise moment when G is to the right. The reader can locate that offset, $r\sin\theta$, as the horizontal distance from P to the vertical weight line in Figure 3.

**Verify.** Picture a horizontal, massless rod pointing right with equal masses $m/2$ at P and at distance $2r$. Adding their weight moments about P gives $0-(m/2)g(2r)=-mgr$, the same value as one downward arrow at G. About G the two weight moments cancel.

**Completed 7 December 2026.** Section 3.5 now derives the single weight arrow in Figure 3 by summing the moments of the pieces before (15). With 1 kg at each end of a horizontal, massless 1 m rod pointing right, the end weights give moments of 0 and −9.8 N m about P. The combined 19.6 N weight at G, 0.5 m from P, gives the same −9.8 N m. About G the two moments are +4.9 and −4.9 N m and cancel.

### 4. Put the shared timestep notation where readers of either recommended method encounter it

Both §5 routes send the reader to §6.3, which recommends Heun or RK4. The definitions of $n$ and $\tau$ sit under “Euler Update”. The common first derivative $\mathbf k_1$ is defined above “Heun's Method”, separated from the RK4 display by the full Heun example. A reader going straight to the RK4 procedure finds a recipe beginning with $\mathbf k_2$ and must search earlier material for its inputs.

**Focused correction.** Put the saved state, timestep duration and derivative function in a short shared introduction to §6.3. Include $\mathbf k_1=\mathbf D(\mathbf s_n,f_n)$ as the first line of each Runge–Kutta recipe. Keep the force timing alongside the stage definitions.

**Verify.** Starting from §5.2, follow the integration link and implement RK4 using the common introduction and the RK4 recipe. Check that all four stages have a defined state, time and force. Run Table 4 with 168 equal steps and compare against the 1 ms RK4 reference as specified in §6.2. The maximum step-end angle difference should round to 0.00969373 rad.

**Completed 7 December 2026.** Section 6.3 introduces the saved state, step times and derivative function before linking directly to the two recommended methods. Each recipe starts with $\mathbf{k}_1$ and specifies the stage forces for continuous inputs and held commands. A fresh implementation of (48)–(49) with the RK4 recipe gave a maximum step-end angle difference of 0.009693729664 rad over 168 steps against the interpolated 1 ms reference. Heun's 0.01 s step from Table 4 reproduced the worked angle increment of 0.000735 rad and angular velocity of 0.14697795 rad/s.

### 5. Make the energy check in Figure 5 reproducible from the simulated state

Section 6.2 uses gains of 0.13 J and 0.44 J to show that two Euler runs add energy to an unforced, damped system. For this audience, “total kinetic and gravitational potential energy” leaves a missing calculation. In particular, G moves with the cart as well as around P, and the extended rod also spins about G.

**Focused correction.** Give the diagnostic beside Figure 5 in one display. With zero potential at the pivot height, use

$$
E=\tfrac12 m_c\dot x^2+\tfrac12 m(\dot x_G^2+\dot y_G^2)+\tfrac12 J\dot\theta^2+mgr\cos\theta .
$$

Identify the two centre-of-mass velocities as $\dot x_G=\dot x+r\dot\theta\cos\theta$ and $\dot y_G=-r\dot\theta\sin\theta$ from §§3.1–3.2. The pole and cart can exchange energy through the hinge. With zero applied force, damping removes energy from their combined motion.

**Verify.** From Table 4, save $E$ at release and subtract it from $E$ after 15 seconds. Forward Euler with steps of 0.005 s and 0.01 s gives gains of 0.13349 J and 0.43918 J, respectively.

**Completed 7 December 2026.** Section 6.2 now gives the energy calculation beside Figure 5, with G's track-relative velocity, the rod's inertia about G and the pivot height as the potential-energy reference. An independent forward Euler calculation using the coupled force and moment balances and Table 4 inputs gave a 15-second energy gain of 0.13348693 J in 3,000 steps of 0.005 s and 0.43917630 J in 1,500 steps of 0.01 s.

### 6. Give the multiple-pole implementation one check with a moving, damped hinge

The two-pole check in §6.3 tests shared cart acceleration, pole order and the use of each $r_i$. Both poles start at rest, so a program that uses the first damping coefficient for every pole can pass that check and the single-pole moving example. The term with $b_{p,i}$ enters both (50) and (51).

**Focused correction.** Add one variant to the existing check. Keep its masses, lengths, $g$, rightward 1 N push and stationary cart. Start both poles upright, with angular velocities 0 and $+1$ rad/s and pivot damping coefficients 0.001 and 0.004 N m s/rad, respectively. Only the second hinge supplies a damping moment at this instant.

**Verify.** Equation (50) should give $(1+0.75\times0.004/0.25)/(1+0.3/4)=0.941395\,\mathrm{m/s^2}$ to six decimal places. Equation (51) should give $-1.412093$ and $-3.064186\,\mathrm{rad/s^2}$. Swap the two complete pole records and check that only the angular accelerations exchange places.

## Checks performed

I traced both reading routes in the HTML, inspected the labels, arrow directions and geometry in the four SVGs, and read the two plotted trajectories. As a check on Figures 2–3, in drawing units with up positive, the hinge force on the pole is $(46,18)$ and its weight is $(0,-64)$. Their sum $(46,-46)$ accounts for the dashed arrow $(-46,46)$. About P, both components of that dashed arrow act anticlockwise, as the §3.5 comparison states.

A fresh numerical evaluation of the recommended accelerations satisfied the original horizontal force and individual pole moment balances in 108 states covering one, two and four poles. The largest absolute residual was below $2\times10^{-15}$ in the corresponding SI units. It reproduced the §6.3 upright and moving single-pole examples, the two-pole example and the worked Heun update to their displayed precision. Using the §6.2 comparison procedure at the three published step counts gave maximum angle differences of 0.00969373 rad (RK4), 0.00999880 rad (Heun) and 0.0099999965 rad (Euler).

The reading assessment is a walkthrough using the stated prerequisites.
