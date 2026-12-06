# Cart-Pole Top-Down Review Plan

## Overall assessment

The article gives a motivated sixth-form maths student a workable route from the physical model to an implementation. The geometry, kinematics, balances, and cart-first evaluation follow a coherent sequence. Figures 1 and 4 establish the geometry, and Figure 2 shows why the internal hinge forces cancel. The hardest transition is using Figure 3 first for moments about G and then for moments about the moving pivot P. The review found no error in the recommended equations (48)–(51) for the stated ideal model.

## Review baseline and status

- Reviewed on 2026-11-30 at `f0d3d5ddae26e2dd4f707ca3f3820c2e33aba3ba` on `task/cart-pole-derivation-review`. The worktree was clean at the start, with no relevant uncommitted changes. [Reviewed article](../../public/research/cart-pole/cart-pole-equations.html)
- On 2026-12-06, checked all seven findings against the article at `c3b5719`. The article and its assets match the 30 November baseline. The plan now focuses on the gaps that remain and puts the smaller changes first.
- Assume basic algebra, calculus, trigonometry, and summation notation, with little prior mechanics. Preserve the article’s clockwise-positive angular coordinate, anticlockwise-positive moments, and cart-first evaluation sequence.
- All seven findings are complete.

## Findings in work order

### Finding 1. Explain the pivot-damping sign on the main route

**Location and consequence.** Both implementation routes in §1 skip §3.7.2, where the pivot-friction sign is explained. When §5.1 repeats $M_f=b_p\dot\theta$ in (32), the reader may wonder how a positive moment opposes positive angular velocity.

**Proposed correction.** Add one sentence beside (32) in §5.1. Positive $\dot\theta$ is clockwise, so the opposing moment is anticlockwise and therefore positive.

**Verification.** Follow either reading route to §5.1 and check that the sentence explains the sign without a detour. With positive damping and $\dot\theta<0$, $M_f$ is clockwise and opposes anticlockwise motion. The damping power is $M_f(-\dot\theta)=-b_p\dot\theta^2$.

**Completed on 2026-12-06.** Added the explanation directly after (32) in §5.1 and traced both implementation routes to it. Checked that the damping moment opposes rotation in either direction for $b_p>0$ and that the damping power is nonpositive for $b_p\geq0$. [Article §5.1](../../public/research/cart-pole/cart-pole-equations.html#assumptions)

### Finding 2. Make Table 5 clear when read on its own

**Location and consequence.** The caption already gives the step-end sampling and the strict $0.01$ rad tolerance, and the steps column identifies the 15-second duration. The table leaves readers to look up what the reported pole-angle error is measured against.

**Proposed correction.** Name the 1 ms RK4 reference and describe the error as the maximum absolute pole-angle difference from it. Keep the caption and column headings short. The prose in §6.2 already explains how the reference angle is interpolated at a candidate step end.

**Verification.** Read the table on its own and identify the reference, measured quantity, comparison times, run duration, and pass criterion. Compare the displayed values against the baseline table.

**Completed on 2026-12-06.** The caption names the RK4 reference and its 1 ms timestep. The caption and headings together give the maximum absolute pole-angle error, step-end sampling, 15-second duration, and strict 0.01 rad tolerance. The lead-in states the aim of using as few steps as possible over 15 seconds. All three data rows match the baseline.

### Finding 3. Clarify the inertial-force moment about P

**Location and consequence.** Figure 3 and the opening of §3.5 already explain why the hinge force has a moment about G and zero moment about P. The sign check after (14) says the inertial force “produces clockwise rotation,” which can make it sound like a physical force. The subscript in $M_G$ can also be read as the point about which the moment is taken, following $M_G^{\mathrm{ext}}$ in §2.1.

**Proposed correction.** Revise the sign check after (14) to describe what the cross product gives. For an upright pole, a rightward inertial-force component at G contributes a negative, clockwise moment about P. Explicitly identify G in $M_G$ as the point where the inertial force is represented.

**Verification.** Trace the weight, translational inertial force, and body inertial moment from Figure 3 into (17). Use the opening of §3.5 to explain why the real hinge force enters the balance about G and drops out about P.

**Completed on 2026-12-06.** Section 3.5 identifies G in $M_G$ as the point where the inertial force is represented. The upright-pole check gives $M_G=-r(\mathbf{F}^i_G)_x$, a clockwise moment for a rightward component. Traced Figure 3's three moment terms into (17) and checked that its hinge force has a positive moment about G and zero moment about P.

### Finding 4. Extend the track-contact check to multiple poles

**Location and consequence.** Section 5.1 sends both implementation routes to the contact check in §3.7.1. Equation (22) gives the required support reaction for one pole. Each pole can pass a separate check even when the combined vertical load requires a downward reaction.

**Proposed correction.** Introduce the multiple-pole contact check in §3.8, after the multiple-pole equations. Use $N_c=m_{\mathrm{tot}}g+\sum_i m_i\ddot y_{G_i}$, with $m_{\mathrm{tot}}=m_c+\sum_i m_i$ and $\ddot y_{G_i}=-r_i(\ddot\theta_i\sin\theta_i+\dot\theta_i^2\cos\theta_i)$ from (8). For support from below, $N_c=0$ is the unloaded boundary and $N_c<0$ means the fixed-height model requires a downward reaction the support cannot supply. Link §5.1 to the check for each model.

**Verification.** Reduce the indexed balance to (22) for one pole and follow both links from §5.1. With a 1 kg cart, two 1 kg upright poles, $r_i=0.5$ m, $g=9.8$ m/s², and $\dot\theta_i^2=30$ s⁻², the test gives $+4.6$ N for the cart with either pole alone and $-0.6$ N with both poles attached.

**Completed.** Added the indexed balance after (43) in §3.8, as requested. Verified the single-pole reduction, unloaded boundary, and two-pole example. The links in §5.1 lead to §3.7.1 for one pole and §3.8 for multiple poles. [Multiple-pole check](../../public/research/cart-pole/cart-pole-equations.html#multiplePoleTrackContact)

### Finding 5. Give the implementation route a worked checkpoint

**Location and consequence.** Sections 5.2–5.3 and 6.3 give the evaluation order. One numerical result would let a reader check force and angle signs and catch an Euler implementation that updates positions using the new velocities.

**Proposed correction.** Add one worked step immediately after the Euler update in §6.3. Use the physical parameters from Table 4 and set the example’s own initial state to $(x,\dot x,\theta,\dot\theta)=(0,0,0,0)$. Apply a 1 N rightward force for a 0.01 s step.

**Verification.** The upright, stationary state gives $\ddot x=f/(m_c+m/4)\approx+0.975610$ m/s² and $\ddot\theta=-3\ddot x/(4r)\approx-1.463415$ rad/s² using (48)–(49). Forward Euler uses the old velocities, so $x$ and $\theta$ remain zero while $\dot x\approx+0.00975610$ m/s and $\dot\theta\approx-0.01463415$ rad/s.

**Completed.** Added the example after the Euler update in §6.3. Direct evaluation of (48)–(49) reproduced the displayed values. Using the updated velocities for the position and angle would give nonzero values, so the example checks the saved-state update. [Worked Euler step](../../public/research/cart-pole/cart-pole-equations.html#eulerExample)

### Finding 6. Qualify the optional wheel-bearing interpretation

**Location and consequence.** Equation (26-R) gives the equivalent horizontal resistance from bearing damping. The rim-force explanation in §3.7.1 can be read as giving the total horizontal contact force on an accelerating wheel.

**Proposed correction.** Explain (26-R) for one passive wheel rolling without slipping. Define $r_w$ as its radius and $b_w$ as its bearing damping coefficient. Identify the formula as the damping contribution and mention that an accelerating wheel also needs rim force to change its angular speed, with signed contribution $-I_w\ddot x/r_w^2$ for spin inertia $I_w$.

**Verification.** At constant speed the inertia contribution vanishes. With $b_w=0$ and $\ddot x>0$, a backward rim force supplies the moment needed to increase the wheel’s clockwise angular speed.

**Completed.** Section 3.7.1 defines the damping contribution in (26-R) for one undriven wheel and gives the additional rim force from spin inertia. Checked the moment balance about the axle at constant speed and for acceleration in both directions with zero bearing damping.

### Finding 7. Distinguish Wieland’s effective force from the local inertial term

**Location and consequence.** Appendix E compares Wieland’s single-pole equations (9)–(10). Wieland’s indexed $\tilde F_i$ in (11) is the pole’s contribution to the cart equation’s numerator after elimination. The same symbol in §3.8 equation (36) denotes the horizontal inertial force before its cart-acceleration term is collected on the left.

**Proposed correction.** Use the existing Appendix E mappings to connect (11)–(12) to (46)–(47), with $l_i\mapsto r_i$, $g_W=-g$, $-\mu_c\sgn(\dot x)\mapsto F_f$, and $\mu_{p,i}\dot\theta_i\mapsto M_{f,i}$. Label the mapped Wieland quantities so the relation is unambiguous. The local inertial force equals Wieland’s effective force minus his effective mass times $\ddot x$. Clarify in the notation table that the track and angle ranges are experimental limits. [Wieland’s chapter and source scans, pp. 100–101](../sources.md)

**Verification.** Compare the indexed numerator, denominator, and angular equation term by term with (46)–(47), then recover the existing single-pole comparison at $N=1$. For an upright pole with zero angular velocity in an accelerating cart, Wieland’s effective force is zero, his effective mass is $m_i/4$, and the local inertial force is $-m_i\ddot x/4$.

**Completed.** Appendix E maps Wieland's indexed equations and relates the mapped effective force and mass to (36). The notation table identifies the experimental track and angle limits. Checked the formulas and ranges against the scans of pp. 100–101, matched the numerator, denominator, and angular equation to (46)–(47), and verified the single-pole reduction and upright case. An independent solve of the coupled force and moment balances over 1,000 states with one to five poles reproduced the mapped accelerations within $3\times10^{-14}$ in SI units. [Appendix E comparison](../../public/research/cart-pole/cart-pole-equations.html#wielandMultiplePoles)

## Completed checks and remaining uncertainty

- Reconstructed the combined horizontal balance and the pole’s moment balance about G from the real hinge forces. Checked dimensions, damping signs, denominator bounds, the one-pole reduction, point-mass and uniform-rod inertia, upright and downward rest, and the horizontal-pole case. Checks across 1,000 states with one to four poles gave force, moment, and power residuals below `3.1e-14` in SI units.
- Followed the advertised reading routes and checked all 44 internal fragment links and equation tags (1)–(51). Inspected the SVG geometry and captions for Figures 1–4 and viewed both numerical plots. A fresh browser-rendering check remains outside the completed verification.
- Independently reproduced the Table 5 passing step counts of 168 for RK4, 1,053 for Heun RK2, and 1,203,384 for Euler, along with the adjacent coarser failures. The 5 µs RK4 reference differed by about `7.34e-11` rad at shared grid points. Using the finer reference for all six comparisons preserved every outcome. The Figure 5 Euler energy gains were 0.133487 J and 0.439176 J. The existing companion analysis binary reproduced §6.4’s precision figures.
- Confirmed the Barto and Wieland mappings against the primary equations and the published experiment descriptions. Barto’s authors confirmed the printed gravity-sign error. Cannon’s reproduced equations reduce to the article’s frictionless pair. Direct verification of his p. 705 transcription relies on the earlier photo check. [Source records](../sources.md)
- Confirmed that the local companion README at `33e1f7d7de5d687b2e76be3f9c40690b53bf2575` contains the reproduction section. The public pinned page did not load during this review. [Pinned reproduction instructions](https://github.com/colgreen/cartpole-physics/blob/33e1f7d7de5d687b2e76be3f9c40690b53bf2575/README.md#reproduce-table-5)
- On 2026-12-06, recalculated the track-contact and Euler checkpoints, checked the indexed effective-force relation, and rechecked Wieland’s (11)–(12) and experiment ranges against the local scans of pp. 100–101.

## Resume

For later revisions, read the project summary and memory map, confirm the current Git revision and working-copy changes, and use the checks above to verify the relevant article sections. [Project summary](../summary.md) · [Memory map](../map.md)
