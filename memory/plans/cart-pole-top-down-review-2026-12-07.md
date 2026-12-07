# Cart-pole derivation review, 7 December 2026

## Overall assessment

A motivated sixth-form maths student can get from Figure 1 to a working simulation. The sequence works particularly well from §3.1 onwards. The reader locates G using familiar trigonometry, differentiates to find its acceleration, and then uses two balances to find the cart and pole accelerations. Figure 2 shows why the hinge forces cancel for the combined system. The comparison beside Figure 3 in §3.5 shows why the same hinge force matters when taking moments about G and drops out when taking moments about P. Sections 4–5 make the choice of a uniform rod and linear damping explicit. Section 6.3 gives enough detail to implement Euler, Heun, or RK4, including which state to use for each evaluation.

The hardest part of a first reading comes before the algebra. The student meets the force and moment diagrams before knowing exactly what the two balances will solve for. More importantly, the explanation of one dashed arrow attributes its direction to the pole's motion. That can give the reader a wrong physical rule even when they reproduce every sign in the equations. I found no error in the recommended equations (48)–(51).

I reviewed the [article](../../public/research/cart-pole/cart-pole-equations.html) at revision **c849220**, followed both reading routes, and inspected all six figures. The findings below are proposed edits in priority order.

## Prioritized findings

### 1. Correct the reason for the inertial-force direction

**Resolved 7 December 2026.** Section 2.1 now obtains G's track-relative acceleration from the hinge force and weight in Figure 3. It gives the illustrated angle (about 35° clockwise from upright) and explains that the vertical hinge force also depends on angular speed and angular acceleration at that instant. Section 3.5 uses the two components of the dashed arrow to explain its positive moment about P. Figure 2's cart weight and track reaction were rescaled to match the isolated pole in Figure 3.

**Verification of the edit.** On a common force scale, the pole weight is 64 drawing units and the cart-on-pole force has components $(46,18)$, taking right and up as positive. Thus $\mathbf a_G/g=(46,-46)/64$. For the uniform rod in Figure 3, taking moments about G gives $r\ddot\theta/g=-1.28332$. Equation (19) then gives $\ddot x/g=2.78757$. With a cart inertial-force magnitude of 60 drawing units, the cart weight must be $60/2.78757=21.524$ units and the track reaction $21.524+18=39.524$. Reading the revised SVG paths back gave zero net force in each dynamic-equilibrium diagram. The tangent projection and (19) agreed within $0.00001g$, and the inward radial component was positive. Both SVGs were rendered and inspected. The two-speed check below reproduced the stated reversal.

**High priority.** In §2.1, the description of Figures 2–3 goes from a rightward cart acceleration and an anticlockwise pole acceleration to an up-left inertial force at G. The second bullet in §3.5 explains the arrow by saying that cart and centripetal acceleration “oppose G's motion”. A reader could infer that an inertial force opposes velocity like friction. The centripetal term is perpendicular to G's velocity relative to P. The dashed arrow points opposite to G's *total acceleration relative to the track*, which also depends on angular speed.

**Correction.** Read Figure 3 directly from its solid arrows. In this snapshot the cart pushes the pole right and up at P, and the pole's weight exceeds the upward part of that push. Their resultant points right and down, so the dashed inertial-force arrow points left and up. Use that arrow's line of action to explain its positive moment about P. If the force arrows are intended to share a quantitative scale, derive them all from one state. On a common scale Figure 2's shaft lengths imply a clockwise tangential acceleration relative to P, while the text specifies anticlockwise angular acceleration.

**Verify.** In the frictionless model, take the Table 4 masses, length and gravity, $\theta=\pi/6$, and $f=10$ N. At $\dot\theta=0$ and $3$ rad/s, (19)–(20) give $\ddot x>0$ and $\ddot\theta<0$ in both cases. Yet (8) gives $\ddot y_G=+1.175$ and $-2.652$ m/s² respectively. The vertical inertial-force arrow reverses. For a scaled drawing, project $(\ddot x_G-\ddot x,\ddot y_G)$ onto the positive tangent $(\cos\theta,-\sin\theta)$ and check it equals $r\ddot\theta$. At the reviewed revision, the Figure 2 lengths gave $\ddot x/g=60/76$, $(\ddot x_G,\ddot y_G)/g=(46,-46)/64$, and a projection of about $+0.35g$.

### 2. Give the reader the question that the two balances answer

**Resolved 7 December 2026.** The opening paragraph of §3 now names the known state and applied force, asks for the two accelerations, and connects each balance to its figure. It explains why the calculation starts with G's acceleration relative to P.

**Verification of the edit.** Before (1), the paragraph identifies both unknowns and gives each reason for eliminating the hinge force. Tracing its two balances through the derivation leads to (12) for the combined system and (18) for the pole alone. Section 3.6 solves for cart acceleration in (20) and uses that value in (19) for angular acceleration.

**Medium priority.** Section 1's reading routes say where to go. Section 2.1 introduces force balance, moment balance about G, and dynamic equilibrium. Its closing paragraph explains the advantage of taking moments about P, but the two unknowns and the reason for choosing *both* systems only come together in §3.5, after (12). At (1) a student can reasonably think the goal is to find G's position, or that they must also solve for the hinge force.

**Correction.** Open §3 with the problem at one instant. Given the current position and motion and the applied push, what are $\ddot x$ and $\ddot\theta$? Explain that Figure 2 gives one horizontal equation because the hinge forces cancel. Figure 3 gives a second equation because the hinge force passes through P. Finding G's acceleration first supplies terms needed in both. This takes one short paragraph and gives the detailed differentiation a purpose.

**Verify.** Stop a first-time reader immediately before (1). Ask them to name the two unknowns, point to the body or bodies used for each equation, and explain the two different reasons the hinge force disappears. After §3.6 they should be able to identify those equations as (12) and (18) and say why (20) is evaluated before (19).

### 3. Keep the applied input comparable when checking the timestep

**Resolved 7 December 2026.** Section 6.3 distinguishes the controller's update interval from the integration timestep. The Euler instructions use the latest controller force. The timestep check explains how to replay the same forces and compare states at matching times.

**Verification of the edit.** I ran classical RK4 using (48)–(49), the Table 4 physical parameters, and the upright state at rest from §6.3. Both runs applied $+1$ N for the first 20 ms and $-1$ N for the next 20 ms. I checked every derivative evaluation, including the two at 20 ms. The final stage of the preceding step used $+1$ N and the first stage of the new step used $-1$ N.

| Step (ms) | Time (ms) | $x$ (m) | $\dot x$ (m/s) | $\theta$ (rad) | $\dot\theta$ (rad/s) |
| ---: | ---: | ---: | ---: | ---: | ---: |
| 20 | 20 | 0.000194999248 | 0.019494140812 | −0.000292583787 | −0.029261097709 |
| 10 | 20 | 0.000194999242 | 0.019494141234 | −0.000292583715 | −0.029261106892 |
| 20 | 40 | 0.000389564027 | −0.000030468106 | −0.000586001902 | −0.000108829737 |
| 10 | 40 | 0.000389564043 | −0.000030468108 | −0.000586002266 | −0.000108829733 |

**Medium priority.** Section 5 takes $f(t)$ as an input. Section 6.3 tells the reader to reduce the timestep to check accuracy and to choose a fresh force at the start of every step, possibly from a controller. Following both instructions literally can double the controller's decision rate. A difference between trajectories can then reflect the changed pushes as well as integration error. The zero-force experiment in §6.2 cannot expose this ambiguity.

**Correction.** Add one sentence to the timestep advice. When testing integration accuracy with a sampled controller, keep its update times fixed and divide each interval of constant force into smaller integration steps. For a repeatable comparison that isolates integration error, a saved sequence of forces can be replayed at the original times.

**Verify.** Use a rightward push for the first 20 ms and a leftward push for the next 20 ms. Compare one 20 ms RK4 step per push with two 10 ms steps per push. Both runs must reverse the input at 20 ms, use the same force for every RK stage within each interval, and report the states at 20 and 40 ms.

### 4. Make the meaning of the moment subscript visible at first use

**Resolved 7 December 2026.** Section 3.5 now defines $M_G$ immediately before the comparison table. The inertial-force row names G as the point of application and describes the moment about P before giving its symbol and sign.

**Verification of the edit.** The row alone identifies G as the point where the force acts, gives its zero moment about G, and shows its positive moment about P in Figure 3. Equation (13) uses the position vector from P to G, consistent with that last column.

**Lower priority.** In §2.1 and (A2), the G in $\sum M_G^{\mathrm{ext}}$ identifies the point *about which* moments are taken. In the §3.5 comparison table and (13)–(17), the G in $M_G$ identifies *where the inertial force acts*. The prose explains this immediately after the table. In the table itself, a student applying the earlier convention could read $M_G>0$ as a moment about G, directly beside the entry saying that this force has zero moment about G.

**Correction.** Introduce $M_G$ immediately before the table as “the moment **about P** of the inertial force **at G**”. In the corresponding table cell, put the description before the symbol. This local edit preserves (13)–(17) and lets the reader use the convention on first sight.

**Verify.** Give a reader Figure 3 and the table with the following prose covered. Ask where $\mathbf F_G^i$ acts, about which point its moment is zero, and about which point (13) calculates its moment. The answers should be G, G, and P respectively.

### 5. Give the multiple-pole implementation one independent check

**Lower priority.** Sections 5.3 and 6.3 specify the shared cart acceleration and the order of calculation correctly. Both worked checks in §6.3 exercise a single pole. Code that uses only the first pole in (50), or reuses its angle in every call to (51), can pass both. Figure 4 gives the geometry but no numerical result for two distinct poles.

**Correction.** Add a compact check beside the multiple-pole derivative in §6.3. Let $m_c=1$ kg, $g=9.8$ m/s², and $f=1$ N. Start at rest with an upright pole $(m_1,r_1)=(0.1~\mathrm{kg},0.5~\mathrm m)$ and a right-horizontal pole $(m_2,r_2)=(0.2~\mathrm{kg},0.25~\mathrm m)$. All velocity-dependent terms vanish. Equation (50) gives $\ddot x=1/(1+0.1/4+0.2)=0.816327$ m/s². Equation (51) then gives $\ddot\theta_1=-1.224490$ and $\ddot\theta_2=+29.400000$ rad/s².

**Verify.** Exchange the two pole records. The cart acceleration must stay the same and the angular accelerations must exchange places. Remove the horizontal pole and the result must agree with the existing upright single-pole example.

## Checks performed during review

I independently evaluated the uniform-rod equations and substituted the accelerations back into the horizontal balance and each pole's moment balance from §§3.7.3 and 3.8. Across 126 states and inputs with one, two, and three poles, the largest absolute residuals were below $7\times10^{-16}$ N and $2\times10^{-16}$ N m respectively. Both §6.3 single-pole examples agreed to the printed precision. I also calculated the force-direction counterexample and two-pole values above. The first-time-reader prompts are acceptance checks for a future edit.
