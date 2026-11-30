# Cart-Pole Top-Down Review Plan

## Overall assessment

The article gives a motivated sixth-form maths student a workable route from the physical model to an implementation. The geometry, kinematics, balances, and cart-first evaluation follow a coherent sequence. Figures 1 and 4 establish the geometry, and Figure 2 shows why the internal hinge forces cancel. The hardest transition is using Figure 3 first for moments about G and then for moments about the moving pivot P. The review found no error in the recommended equations (48)–(51) for the stated ideal model.

## Review baseline and status

- Reviewed on 2026-11-30 at `f0d3d5ddae26e2dd4f707ca3f3820c2e33aba3ba` on `task/cart-pole-derivation-review`. The worktree was clean at the start, with no relevant uncommitted changes. [Reviewed article](../../public/research/cart-pole/cart-pole-equations.html)
- The first assessment followed the article in reading order after the required memory summary and map. The detailed earlier reviews were consulted after that first assessment.
- Assume basic algebra, calculus, trigonometry, and summation notation, with little prior mechanics. Preserve the article’s clockwise-positive angular coordinate, anticlockwise-positive moments, and cart-first evaluation sequence.
- All seven findings are open for discussion. Work through them in the order below, agreeing on each focused change before editing the article and verifying that change before moving on.

## Findings in discussion order

### 1. Make the shift from G to P explicit

**Location and consequence.** Section 2.1, Figure 3, and §3.5, especially (14) and (17). The actual hinge force supplies the moment about G. About P, the hinge force has zero moment, while the weight and inertial force acquire lever arms. The sign check after (14) describes the inertial force as producing rotation, and the G subscript in $M_G$ can be mistaken for the point about which the moment is taken.

**Proposed correction.** Add a short bridge identifying the terms in each balance. Explain that the G in $M_G$ denotes the point of application of the inertial force and that its moment is taken about P.

**Verification.** Trace the three signed terms in (17) back to Figure 3. From the same figure, identify the actual force that gives the moment about G and explain why its moment about P vanishes.

### 2. Extend the track-contact check to multiple poles

**Location and consequence.** Section 5.1 sends both implementation routes to §3.7.1 and (22), which gives the required support force for one pole. Applying that equation to each pole separately can miss loss of contact.

**Proposed correction.** Add the indexed balance $N_c=m_{\mathrm{tot}}g+\sum_i m_i a_{G_i,y}$ alongside (22). Retain the condition that support from below can exert only an upward reaction.

**Verification.** Reduce the indexed balance to (22) for one pole. With a 1 kg cart, two 1 kg upright poles, $r_i=0.5$ m, $g=9.8$ m/s², and $\dot\theta_i^2=30$ s⁻², either pole alone requires $+4.6$ N of support and the pair requires $-0.6$ N.

### 3. Explain the pivot-damping sign on the main route

**Location and consequence.** The jump from §1 to §3.7.3 bypasses the sign explanation in §3.7.2. A reader reaching the repeated equation (32) in §5.1 may wonder why resistance has a positive sign in $M_f=b_p\dot\theta$.

**Proposed correction.** Explain beside (32) in §5.1 that positive angular velocity is clockwise and its opposing moment is anticlockwise, which is positive under the moment convention.

**Verification.** Check both signs of angular velocity. The rotational damping power is $-b_p\dot\theta^2$ and is nonpositive for $b_p\geq0$.

### 4. Give the implementation route a worked checkpoint

**Location and consequence.** Sections 5.2–5.3 and 6.3 give the evaluation order. A first-time implementer has no immediate expected output for checking the input sign, angle sign, or saved-state update.

**Proposed correction.** Add one Euler step to §6.3. Use the physical parameters from Table 4, start the cart and upright pole at rest, apply a 1 N rightward push, and take a 0.01 s step.

**Verification.** Equations (48)–(49) give $\ddot x\approx+0.975610$ m/s² and $\ddot\theta\approx-1.463415$ rad/s². For the first Euler step, position and angle stay at their initial values, and their rates become $+0.00975610$ m/s and $-0.01463415$ rad/s.

### 5. Qualify the optional wheel-bearing interpretation

**Location and consequence.** Section 3.7.1 and equation (26-R) give the bearing damping as an equivalent horizontal resistance. The explanation can be read as giving the entire rim force on an accelerating wheel.

**Proposed correction.** Define $r_w$ as the wheel radius and specify whether $b_w$ is for one wheel or an aggregate. Describe (26-R) as the damping contribution. A passive rolling wheel with spin inertia $I_w$ also needs a rim-force contribution $-I_w\ddot x/r_w^2$ to change its angular speed.

**Verification.** Check the constant-speed case, which isolates bearing damping, and the accelerating zero-damping case, which still requires rim force when the wheel inertia is finite.

### 6. Distinguish Wieland’s effective force from the local inertial term

**Location and consequence.** The notation in Appendix E resembles that in §3.8 equation (36), but Wieland’s effective numerator contribution is a different quantity. Appendix E currently compares the single-pole pair, leaving the multiple-pole reader to make the indexed connection.

**Proposed correction.** Add a short comparison linking Wieland’s (11)–(12) to (46)–(47) under the mapped friction and gravity conventions. In Wieland’s notation the local inertial-force contribution is $\tilde F_i-\tilde m_i\ddot x$. Identify the tabulated angle and track ranges as experimental limits. [Wieland’s original chapter, p. 100](https://citeseerx.ist.psu.edu/document?doi=8d49ac0ec35b434747118f045d4098f822b92aa1&repid=rep1&type=pdf)

**Verification.** Substitute an upright uniform pole with zero angular velocity and an accelerating cart. Wieland’s effective numerator contribution is zero and the local inertial-force contribution is $-m_i\ddot x/4$.

### 7. Put the scope of the numerical comparison in Table 5

**Location and consequence.** Section 6.2 and the conclusion constrain the claims to the experiment. Read on its own, Table 5’s error column leaves the reference and sampling rule to the surrounding prose.

**Proposed correction.** Name the measured quantity in the table as the maximum sampled pole-angle difference from the RK4 reference. Include the candidate step-end sampling and the 15-second duration in the caption or heading.

**Verification.** Read the table independently of the surrounding section and confirm that the reference, measured variable, sampling times, and tolerance are clear.

## Completed checks and remaining uncertainty

- Reconstructed the combined horizontal balance and the pole’s moment balance about G from the real hinge forces. Checked dimensions, damping signs, denominator bounds, the one-pole reduction, point-mass and uniform-rod inertia, upright and downward rest, and the horizontal-pole case. Checks across 1,000 states with one to four poles gave force, moment, and power residuals below `3.1e-14` in SI units.
- Followed the advertised reading routes and checked all 44 internal fragment links and equation tags (1)–(51). Inspected the SVG geometry and captions for Figures 1–4 and viewed both numerical plots. A fresh browser-rendering check remains outside the completed verification.
- Independently reproduced the Table 5 passing step counts of 168 for RK4, 1,053 for Heun RK2, and 1,203,384 for Euler, along with the adjacent coarser failures. The 5 µs RK4 reference differed by about `7.34e-11` rad at shared grid points. Using the finer reference for all six comparisons preserved every outcome. The Figure 5 Euler energy gains were 0.133487 J and 0.439176 J. The existing companion analysis binary reproduced §6.4’s precision figures.
- Confirmed the Barto and Wieland mappings against the primary equations and the published experiment descriptions. Barto’s authors confirmed the printed gravity-sign error. Cannon’s reproduced equations reduce to the article’s frictionless pair. Direct verification of his p. 705 transcription relies on the earlier photo check. [Source records](../sources.md)
- Confirmed that the local companion README at `33e1f7d7de5d687b2e76be3f9c40690b53bf2575` contains the reproduction section. The public pinned page did not load during this review. [Pinned reproduction instructions](https://github.com/colgreen/cartpole-physics/blob/33e1f7d7de5d687b2e76be3f9c40690b53bf2575/README.md#reproduce-table-5)

## Resume

Read the [project summary](../summary.md) and [memory map](../map.md), confirm the current Git revision and working-copy changes, and open Figure 3 and §3.5. Discuss finding 1 with the user before making the first article edit.
