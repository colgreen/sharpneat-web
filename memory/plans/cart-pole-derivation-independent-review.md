# Cart-Pole Derivation Independent Review Plan

- Reviewed: 2026-07-22
- Reviewed page: `public/research/cart-pole/cart-pole-equations.html`
- Status: F24-F30 implemented and verified in the working tree on 2026-11-28.
- Earlier reviews closed in `f77aaea` (F1-F17) and `f0c7a3c` (F18-F23).

## Review Goal

Review the current sequence, correctness, and pedagogical completeness of the cart-pole derivation for a reader who understands basic algebra, calculus, and trigonometry but should not have to supply missing mechanics knowledge or substantial intermediate algebra.

This was a fresh current-state review. The required repository summary necessarily disclosed that earlier reviews existed and gave a high-level account of their outcomes, but the detailed earlier plan files were deliberately not read until this review's findings and priorities had been established. They were then consulted only to match the repository's plan format and finding-number convention.

This plan does not change the historical status of F1-F23. Where a new finding overlaps an earlier topic, it records why the current page still falls short of the intended-reader requirement under the fresh review's acceptance criteria.

## Priority Meanings

- **P1:** Must address to meet the stated correctness, sequencing, or intended-reader accessibility requirement.
- **P2:** Important improvement to conceptual accuracy, explanatory completeness, or intermediate algebra.
- **P3:** A bounded completeness or reproducibility improvement that does not affect the core equations.

## Overall Assessment

The mathematical core is sound. No incorrect final equation was found. The single- and multiple-pole balances, clockwise-positive angular-coordinate signs, friction signs, inertia substitutions, denominator proofs, and recommended equations are consistent with the stated model.

The paper is not yet fully self-contained for the intended reader. Its algebra is generally careful, but the transition from kinematics to dynamics still assumes mechanics concepts that are either introduced only in appendices after the conclusion or not taught explicitly. The linear reading order also makes the shortest single-pole route difficult to see. One explanatory passage is conceptually contradictory, one multiple-pole substitution omits substantial algebra, several physical assumptions remain scattered or implicit, and the numerical experiment omits an exact parameter needed to reproduce its reported values.

## Verification Performed

- Independently reconstructed the system with kinetic and potential energies

  ```text
  T = (1/2)m_tot x-dot^2
      + mr x-dot theta-dot cos(theta)
      + (1/2)(mr^2+J) theta-dot^2

  V = mgr cos(theta)
  ```

  and generalized loads `Q_x=f+F_f` and `Q_theta=-M_f`.
- Recovered the two coupled balances used by the paper and thereby equations (19)-(20) and (34)-(35).
- Used symbolic substitution to verify that the article's single-pole acceleration expressions make both governing-balance residuals exactly zero.
- Specialized equation (42) to two poles and verified symbolically that equations (42)-(43) make all three governing-balance residuals exactly zero.
- Checked the upright, horizontal-pole, no-input, and rightward-force limiting cases for sign consistency.
- Verified the uniform-pole inertia substitutions and the positivity arguments for the single- and multiple-pole denominators.
- Reviewed the full main paper, Appendices A-B, the local algebra in Appendices C-E, and the figure source descriptions. The external historical publications were not independently re-read during this pass.

## Findings Index

| ID | Priority | Finding | Status |
| --- | --- | --- | --- |
| F24 | P1 | Teach the required mechanics before the derivation uses it | Addressed |
| F25 | P1 | Add free-body diagrams for the combined system and isolated pole | Addressed |
| F26 | P1 | Provide coherent single-pole, multiple-pole, and optional-detail reading routes | Addressed |
| F27 | P2 | Correct the contradictory description of the angular-acceleration terms | Addressed |
| F28 | P2 | Expand the omitted intermediate algebra in the multiple-pole substitution | Addressed |
| F29 | P2 | Consolidate the physical-model assumptions and define the inertia axis | Addressed |
| F30 | P3 | State the exact gravitational parameter used by the numerical experiment | Addressed |

## Detailed Findings

### F24 - Teach the required mechanics before the derivation uses it

**Priority:** P1  
**Location:** Sections 2 and 3.3-3.5; Appendices A-B.

Section 3.3 introduces d'Alembert's inertial force and tells an unfamiliar reader to leave the main derivation and read Appendix A before continuing. Appendix A appears after the conclusion and begins from `sum F = ma`; it soon uses resultant forces, external and internal forces, rigid-body moments, couples, and centre-of-mass dynamics. Section 3.4 also relies on equal-and-opposite pivot forces and their cancellation for the combined system, while section 3.5 relies on weight acting at the centre of mass, a moment balance about the pivot, and the distinction between translational and body rotational inertia.

The current signpost is useful, but navigation does not replace instruction. A reader whose prerequisites are algebra, calculus, and trigonometry still has to supply several mechanics premises or infer them from compact formulas in an appendix.

This overlaps the subject of historical finding F19, but it is a stricter current-state finding rather than a change to F19's recorded outcome. F19 was resolved with a link-and-signposting compromise. The fresh review finds that compromise insufficient for the stated mechanics-naive audience because essential concepts remain outside the forward reading sequence and are not all explained at introductory depth.

**Recommended change:** Add a compact mechanics foundation after the physical model and before the kinematics-to-dynamics transition. It should explain:

1. force as the cause of translational acceleration and Newton's second law `sum F = ma`;
2. weight `mg` as a downward force represented at the centre of mass;
3. Newton's third-law pair at the pivot and why internal forces cancel for a combined-system balance;
4. the distinction between a system balance and an isolated-body balance;
5. moment as force times perpendicular lever arm, with its sign convention;
6. angular acceleration, body moment of inertia, and the rotational relation used here; and
7. d'Alembert's inertial force and inertial couple as bookkeeping terms rather than additional physical forces.

Appendices A-B may remain as fuller references, but the main derivation should contain every premise needed to understand equations (10)-(18) in forward order.

**Success criteria:**

- A reader can proceed from section 2 through equations (10)-(18) without leaving the main sequence for prerequisite mechanics.
- Every physical force or inertial bookkeeping term used in the balances has been introduced and classified before use.
- The reader understands why the centre of mass is used for translation and gravity without being told that an extended pole's mass is physically concentrated there.
- The roles of Newton's second law, Newton's third law, and d'Alembert's rearrangement are distinct.
- Appendices A-B add depth rather than supply an indispensable missing premise.

**Verification:** Perform a forward-only reader walkthrough from section 2 to equation (18), listing every mechanics term at first use and confirming that its meaning and role have already been established.

### F25 - Add free-body diagrams for the combined system and isolated pole

**Priority:** P1  
**Location:** Figure 1 and sections 3.3-3.5; the reaction-force derivations in sections 3.7.1-3.7.2 should remain consistent with the diagrams.

Figure 1 correctly shows the geometry, coordinate frames, applied force `f`, and weight `mg`, but it is not a complete free-body diagram. It does not show a system boundary, the track normal reaction, the equal-and-opposite pivot reactions, or the d'Alembert inertial force and inertial couple used in the selected derivation method.

For a reader without prior mechanics knowledge, prose alone does not make it easy to see why the pivot reaction cancels from the combined horizontal balance, why it reappears when the pole is isolated, or why it produces no moment about P. These relationships are central to equations (12), (18), (22), and (28)-(30).

**Recommended change:** Add two coordinated diagrams near the mechanics foundation:

1. a combined cart-plus-pole diagram with an explicit system boundary and external loads; and
2. an isolated-pole diagram showing weight, the cart-on-pole pivot reaction, the centre-of-mass inertial force, the body inertial couple, lever arm PG, and the declared moment directions.

If ordinary-force and d'Alembert terms share a diagram, distinguish them visually and state that the inertial terms are bookkeeping constructs. Alternatively, use a paired ordinary free-body and dynamic-equilibrium presentation.

**Success criteria:**

- The combined-system diagram makes internal pivot-force cancellation visually explicit.
- The isolated-pole diagram defines the direction of the pivot reaction and shows why its moment about P is zero.
- Physical forces and inertial bookkeeping terms cannot be mistaken for one another.
- Diagram arrows, labels, captions, HTML alternative text, and the signs used in equations (10)-(18), (22), and (28)-(30) agree.
- The diagrams remain legible at the site's normal content width, on a narrow viewport, and when printed.

**Verification:** Trace every term in the horizontal, vertical, and moment balances to exactly one labelled item in the appropriate diagram, while confirming that internal forces appear twice for isolated bodies but not in the combined-system external-force inventory.

### F26 - Provide coherent single-pole, multiple-pole, and optional-detail reading routes

**Priority:** P1  
**Location:** Introduction; sections 3.7-5.3.

The linear sequence places the full friction section after the frictionless single-pole solution, then the multiple-pole derivation, and only then the uniform single-pole specialization and recommended single-pole equations. The main-route notice in section 3.7 successfully allows readers to bypass optional friction-model detail, but there is no equivalent route allowing a single-pole reader to defer section 3.8.

As a result, the shortest conceptual route to equations (48)-(49) is present but not apparent from the page's section order.

This is broader than historical finding F21. F21's navigation solution addresses optional friction detail within section 3.7; F26 addresses the complete single-pole path across sections 3.7-5 and the relationship between the single-pole, multiple-pole, and optional-depth tracks.

**Recommended change:** Prefer a low-churn navigation solution before considering structural reordering:

- Add a concise reading-routes panel to the introduction.
- Identify the single-pole main route as sections 2, 3.1-3.6, 3.7.3, 4.1-4.2, 5.1-5.2, and 6.
- Identify section 3.8, 4.3, and 5.3 as the multiple-pole extension.
- Identify sections 3.7.1-3.7.2 and Appendices C-E as optional modelling and historical detail.
- Add a forward link before section 3.8 that lets a single-pole reader continue directly to section 4.1 or 4.2.

If navigation still proves awkward in a reader walkthrough, consider grouping each single-pole result with its specialization before presenting the indexed extension. Preserve the current static HTML structure unless the stronger reordering is demonstrably necessary.

**Success criteria:**

- A first-time single-pole reader can identify the shortest complete route before beginning the derivation.
- Skipping multiple-pole material does not omit a premise needed by equations (48)-(49).
- A multiple-pole reader can see exactly where the generalization begins and which earlier single-pole results it extends.
- Optional friction and historical comparisons remain available without appearing mandatory.
- All reading-route links have one valid target and use stable section anchors.

**Verification:** Perform separate single-pole, multiple-pole, friction-modelling, and historical-comparison walkthroughs using only the advertised route for each.

### F27 - Correct the contradictory description of the angular-acceleration terms

**Priority:** P2  
**Location:** Section 3.1, explanatory callout after equations (5)-(6).

The callout first states correctly that equations (5)-(6) describe motion only and not the forces that cause it. It later says that the angular-acceleration components describe the relationship between a moment acting on the pendulum and the resulting tangential acceleration of G.

Equations (5)-(6) are kinematic and contain neither moment nor inertia. They identify the tangential acceleration components produced by a specified angular acceleration; the dynamics sections later relate moments to angular acceleration. The current wording therefore contradicts the callout's earlier and more accurate distinction.

**Recommended change:** Replace the later statement with a forward connection, for example: these terms are the tangential-acceleration components associated with `theta-double-dot`; section 3.5 will relate that angular acceleration to moments and rotational inertia.

Also review the opening inventory in section 3.5, which describes the inertial-force moment as arising "as the cart moves beneath the pendulum" even though the same term also contains the `mr^2 theta-double-dot` contribution from motion of the centre of mass around P.

**Success criteria:**

- No kinematic equation is described as already containing a force, moment, mass, or inertia relationship.
- The transition from kinematics to dynamics is explicit.
- The description of `M_G` covers both the cart-acceleration and centre-of-mass rotational-acceleration contributions later exposed in equation (14).

**Verification:** Search the section 3.1 callout and the opening of section 3.5 for causal language and confirm that every force-to-acceleration claim is attached to a dynamics relation rather than equations (5)-(6) alone.

### F28 - Expand the omitted intermediate algebra in the multiple-pole substitution

**Priority:** P2  
**Location:** Section 3.8, especially the transition from the first to the second displayed line after "Substituting (40) into (39)" on the way to equation (41).

The derivation substitutes the nested expression for `theta_i-double-dot` into the cart equation and then jumps directly to three separated sums containing gravity, cart acceleration, and angular velocity. To verify that transition, the reader must distribute the outer minus sign, multiply through by `m_i r_i cos(theta_i)`, expand the inner subtraction, and use linearity to split one sum into several sums.

Those operations are routine for an experienced reader but amount to substantial unshown algebra under this paper's stated pedagogical standard. The later friction-extended indexed derivation uses a similarly dense expression, although it gives more verbal guidance about the outer sign.

**Recommended change:** Expand one generic pole term before restoring the summation. One possible structure is:

```text
A_i = m_i r_i [theta_i-double-dot cos(theta_i)
                - theta_i-dot^2 sin(theta_i)]

substitute equation (40) into A_i
expand the outer products and signs
then write sum_i A_i as the sum of the expanded terms.
```

Retain the existing summation notation; the intended reader does not need a tutorial on sigma notation.

**Success criteria:**

- Every sign and factor in equation (41) can be traced through displayed algebra without reconstructing an omitted multi-operation expansion.
- The gravity, shared-cart-acceleration, and angular-velocity contributions are separated explicitly.
- The friction-extended derivation follows the same named pattern or points back to the fully worked frictionless expansion.
- Equation (41), equation (42), and all later specializations remain algebraically unchanged unless an independently verified error is discovered.

**Verification:** Substitute the revised intermediate expressions back into equation (39), and repeat the existing two-pole symbolic residual check for equations (41)-(43).

### F29 - Consolidate the physical-model assumptions and define the inertia axis

**Priority:** P2  
**Location:** Section 2, table 1, section 3.5, and section 5.1.

The paper states many assumptions correctly, but they are distributed across the physical-model description, friction discussion, and recommended-equations section. Other assumptions remain implicit. A mechanics-naive reader should not have to infer the exact idealization represented by the equations.

In particular:

- the pole should be identified explicitly as rigid;
- the cart is constrained to horizontal translation without pitching or vertical motion;
- the pivot location is fixed relative to the cart;
- gravity is uniform and constant;
- the applied input is an ideal horizontal force rather than a motor or actuator model;
- air resistance, structural flexibility, and wheel rotational dynamics are omitted unless represented through an effective parameter; and
- the wheeled drawing does not imply that wheel rotational inertia appears in the equations.

The definition of `J` as moment of inertia "about its own centre of mass" is also incomplete for a three-dimensional body because an axis is required. Here it is the mass moment of inertia about the axis through G perpendicular to the `xy` plane. Its units should be stated as `kg m^2`.

**Recommended change:** Add a compact assumption inventory in section 2 and make section 5.1 refer back to it before adding the uniform-pole and damping choices. Tighten the definitions of `J` and `J_i` wherever they first appear. State explicitly how wheel rotational inertia is treated: omitted, or represented through a documented equivalent translational mass rather than silently included in ordinary physical cart mass.

**Success criteria:**

- The reader can distinguish physical parameters, ideal constraints, omitted effects, and adopted empirical damping models.
- `J` is defined with its centre, axis, and units.
- Figure 1's wheels do not imply an unmodelled rotational degree of freedom.
- Section 5.1 presents a complete assumption handoff by reference or restatement, rather than listing only inertia and friction choices.
- No new assumption conflicts with the derivation, Figure 1, or the optional wheel-bearing resistance model (26-R).

**Verification:** Build an assumption-to-equation checklist and confirm that every allowed degree of freedom and every omitted physical effect is consistent with the terms present or absent in equations (12), (18), and (48)-(51).

### F30 - State the exact gravitational parameter used by the numerical experiment

**Priority:** P3  
**Location:** Section 6.2, table 4 and the accompanying initial-condition prose.

Table 4 lists the masses, pole length, initial angle, and damping coefficients used in the numerical experiments, but it does not state the exact value of `g`. The general notation table describes terrestrial gravity only as approximately `9.8 m/s^2`. The many-digit reference angle and timestep-threshold values in section 6.2 depend on the exact parameter supplied to the implementation.

The initial angle should likewise be identified as exactly `pi/2` radians if that is how `90 degrees` was initialized, rather than leaving open whether a rounded degree-to-radian conversion was used.

**Recommended change:** Add the exact gravitational magnitude used by the experiment to table 4 and state the exact radian initialization for the pole angle. Keep the prose statement that the applied force and remaining initial state variables are zero, or consolidate all initial conditions and fixed inputs into the table.

**Success criteria:**

- Every physical parameter, initial state value, and fixed input required to reproduce table 5 is stated exactly.
- The value and sign convention for `g` agree with equations (48)-(49).
- The stated angle initialization agrees with the accompanying implementation.
- Re-running the documented setup reproduces the reported reference angle and signed endpoint errors to the displayed precision or to an explicitly stated rounding tolerance.

**Verification:** Re-run the numerical experiment from only the parameters and procedure documented in section 6.2, then compare the reference angle, accepted step counts, and signed errors with table 5.

## Recommended Implementation Order

1. Resolve F24, F25, and F29 as one coordinated mechanics-and-model foundation pass. Agree the force vocabulary, system boundaries, signs, inertia axis, and diagrams before editing later explanations.
2. Resolve F27 against that vocabulary so the kinematics-to-dynamics transition points cleanly into the new foundation.
3. Resolve F28 without changing the governing equations.
4. Resolve F26 after the final section targets and placement of the mechanics material are stable.
5. Resolve F30 and reproduce the numerical values before changing the displayed parameter table.
6. Run the full verification checklist below and record an outcome under each finding.

## Full Verification Checklist

- Re-derive the single-pole balances independently and confirm the revised prose and diagrams use the same signs and system boundaries.
- Repeat symbolic residual checks for the general single-pole and two-pole formulas.
- Confirm main equation numbering remains (1)-(51), including the deliberate repeated displays of (26) and (32), unless a coordinated numbering change is explicitly chosen.
- Check every internal link and equation, section, table, figure, and appendix reference.
- Confirm all MathJax expressions render with no `mjx-merror` element.
- Check the new diagrams and route callouts at desktop and narrow viewport widths and in print layout.
- Confirm diagram captions and HTML alternative text communicate the force inventory and system boundaries.
- Perform a forward-only intended-reader walkthrough of the single-pole route without consulting the appendices.
- Perform the multiple-pole and optional-detail route walkthroughs described under F26.
- Reproduce the section 6.2 endpoint experiment after F30.
- Inspect `git diff --ignore-space-at-eol` so line-ending noise and unrelated worktree content are not mistaken for task changes.

## Completion Condition

This plan is complete when F24-F30 each have a recorded outcome, all success criteria have been met or explicitly superseded by a documented user decision, and the full verification checklist passes.

## Implementation and Verification on 2026-11-28

- **F24.** Section 2.1 teaches the translation and centre-of-mass moment laws, the pivot force pair, system boundaries, and d'Alembert's reformulation. Section 3.5 explains why zero net force permits taking the dynamic-equilibrium moment balance about the moving pivot. The forward walkthrough traced (10) and (11) to the pole inertial force, (12) to the combined-system balance, and (13)–(18) to the moment arm, weight and body inertial moment. Appendices A and B provide optional depth.
- **F25.** Figures 2 and 3 show the combined and isolated force inventories. The combined figure places the equal and opposite pivot reactions in an inset, and the isolated figure shows the cart-on-pole force at P, the offset PG, and the separate body inertial moment. Solid and dashed load arrows distinguish physical forces and inertial terms in colour and monochrome. The captions, alternative text and signs were checked against (10)–(18), (22), and (28)–(30). The former figures 2–4 are now 4–6.
- **F26.** The introduction links to the single-pole, multiple-pole, modelling, and source-comparison routes. The single-pole handoffs skip sections 3.8, 4.3, and 5.3. Section 3.7.3 defines its loads so readers can arrive there directly. The multiple-pole route includes the uniform-pole inertia derivation in 4.1 and the shared assumptions in 5.1. Both optional routes begin at their own headings. Every same-page link resolves to a unique target.
- **F27.** Section 3.1 now connects angular acceleration to tangential acceleration and points ahead to the moment balance for their dynamical cause. Section 3.5 names the cart and tangential contributions to the inertial-force moment and explains why the radial component vanishes.
- **F28.** Section 3.8 expands the signed contribution of one pole, then restores the sums. The friction extension identifies the two signs that give the added moment term. Exact symbolic substitution after clearing denominators gave zero residuals for both single-pole balances and all three two-pole balances. Numbered equations and their tags agree with the July checkout, including the deliberate repetitions of (26) and (32).
- **F29.** Section 2 consolidates the degrees of freedom, gravity and ideal applied force, and resistance terms. In the collaborative walkthrough the user chose a cart-level description over the proposed explicit discussion of wheel inertia. Table 1 defines \(m_c\) as the total cart mass including the wheels. The first definitions of \(J\) and \(J_i\) specify the axes perpendicular to the plane through the respective centres of mass and the units kg m². Section 5.1 references the shared assumptions before choosing slender uniform poles and linear friction.
- **F30.** Table 4 now gives \(g=9.8\,\mathrm{m/s^2}\) and \(\theta(0)=\pi/2\), checked against the C# source. The prose specifies 15 seconds, \(f=0\), and the remaining zero initial values. Independent double-precision integration using the documented equations and parameters matched the RK4, Heun, and Euler threshold counts (168, 426, and 1,203,384) and all displayed signed errors. The reference values from the C# record and the independent rerun differed by about \(7\times10^{-15}\) rad. The paper now reports the common rounded reference \(2.8896449084417\) rad.

Chrome rendered both diagrams and captions at desktop width, at a 370 px content width, and with the site's print stylesheet. The print export produced two pages for the figure excerpt. The full paper rendered 736 MathJax expressions with zero MathJax error elements.

## Collaborative Walkthrough

The user accepted the introduction's reading routes. Section 2 now treats the cart as a whole and offers a guided slab on a frictionless surface as an alternative picture. The user wants plainer English and an adult tone for a bright sixth-form maths student who may be new to mechanics. The opening of section 2.1 uses two opposing forces on the cart to introduce net force and Newton's second law.

The editorial review of the remainder of section 2.1 found four places to simplify. Explain what G represents before giving its equation. Use the pair of forces at the hinge to explain Newton's third law and the choice of system. Put the door example ahead of the formal moment definition. In the dynamic-equilibrium passage, show the algebraic rearrangement before naming it and explain the move from G to P in terms of the zero net force including the inertial term. Use the figure captions to guide readers to the relevant arrows.

The user approved the fresh review's changes. Section 2.1 now leads with the door example for moments and shows d'Alembert's rearrangement before naming the method. The shorter captions focus on the two balances. Section 3.5 explains the shift to the moving pivot just after introducing the component rule for moments.

The user approved the new “Forces and the system boundary” sequence after a closer review of the transition to the pole. The passage explains why Newton's second law uses the acceleration of the centre of mass for the turning pole. A pole hanging at rest illustrates the vertical force at the pivot. The horizontal and vertical force balances are stated in words, and the hinge pair motivates the distinction between the pole alone and the combined system. The vector equation is introduced at the start of “Dynamic equilibrium” with the net force written as \(\mathbf{F}_{\mathrm{net}}\).

## Checklist Follow-up

- **Single-pole route (F24, F26) passed.** A forward reading through sections 2, 3.1–3.6, 3.7.3, 4.1–4.2, 5.1–5.2, and 6 traced the balances (12) and (18) through the friction extension (34)–(35), uniform-pole specialization (44)–(45), and linear damping substitutions (26) and (32) to (48)–(49) and the Euler update. Section 5.1 repeats both damping laws. The route is self-contained after defining the hinge-force notation and radial unit vector on the main path, clarifying the moment-reference change about P, and explaining how to read the Euler update for one pole.
- **Multiple-pole route (F26) passed.** After the shared material through section 3.7.3, section 3.8 extends the balances to $N$ poles with separate pivots on the same cart. The walkthrough followed (42)–(43) through the indexed inertia identity in section 4.1, the specialization (46)–(47) in section 4.3, and the shared damping assumptions in section 5.1 to (50)–(51) in section 5.3. New links at the ends of sections 4.1 and 5.1 let readers skip the single-pole results. Section 5.1 gives the cart damping units. A two-pole example satisfied the horizontal balance and both moment balances to floating-point precision, and the one-pole case agreed with (48)–(49).
- **Optional friction-modelling route (F26) passed.** The reading guide now points to the physical model and inertial-force derivation before either friction section. The cart-track section uses the combined vertical balance to obtain $N_c$ and distinguishes zero normal force from a calculated negative reaction. The pivot section defines the sign function locally and uses the isolated pole's force balances to obtain the bearing load. Each route distinguishes reaction-dependent Coulomb friction from the adopted linear damping model. Both guide links resolve, and the signs in (21) and (27) were checked for positive, negative, and zero velocity.
- **Historical-comparison route (F26) passed.** The introduction links directly to each appendix. The walkthrough used the displayed source equations and notation tables to reach the same uniform-pole equations (44)–(45). Cannon's equations have zero friction, Barto's use an angular-acceleration-first elimination and agree with the local equations when $g$ is positive, and Wieland's agree using the signed source value $g_W=-g$. The negative value listed by Barto reverses the gravitational contribution near upright. The sign used in Barto's simulations remains undetermined. Each appendix links to section 4.2, and Appendices D and E explain the sign function in their mapping tables. Numerical checks at three states reproduced the matching accelerations from the displayed forms.
- **Internal cross-reference audit passed.** All 41 same-page links resolve to the intended targets. The home-page link, stylesheets, and local images resolve in the site tree. The equation, section, table, figure, and appendix references in prose were checked against their targets. Main equation numbering is (1)–(51), with identical repeated displays of (26) and (32). Section 3.8 now points to the horizontal-balance derivation of (39) and names the indexed result of rearranging (38). The Cannon note identifies the XY equations used in the main derivation, and Appendices D and E identify table 5 as the article's own final-angle experiment.

### F29 Assumption Check

The model assumptions agree with equations (12), (18), and (48)–(51).

| Assumption | Equation check |
| --- | --- |
| The cart translates horizontally and each fixed hinge moves with it. | Equation (12) includes the cart inertia and the horizontal acceleration of the pole's centre of mass. The track reaction and weights are vertical. The hinge force cancels in the combined balance and has zero moment about its pivot in (18). |
| Each rigid pole rotates in the plane. | Equation (18) uses the sum $mr^2+J$, with $J$ about the axis through G perpendicular to the plane. The slender uniform-pole choice gives $r=L/2$ and pivot inertia $4mr^2/3$, with the same identity for each pole in (50)–(51). |
| Gravity is uniform and $f$ is a prescribed horizontal force. | Equation (18) has the weight moment $-mgr\sin\theta$ on the left. The solved equations give $+g\sin\theta$ in the pole equation and the corresponding coupling in the cart equation. The input $f$ enters the cart balance directly. |
| The recommended model uses cart and pivot damping and omits other losses and flexibility. | Equations (12) and (18) are frictionless. Equations (48)–(51) carry one cart damping force and a damping moment for each pole. Their total damping power is $-b_c\dot x^2-\sum_i b_{p,i}\dot\theta_i^2\leq 0$ for nonnegative coefficients. |
| The cart is modelled as a single translating body. | The user-approved cart-level model uses $m_c$ including the wheels. Equation (26-R) gives an optional resistance force using the rolling relation, with equivalent cart damping coefficient $b_w/r_w^2$. |
| Several poles use separate pivots on the same cart, with collisions omitted. | Equation (50) sums the pole contributions. Each instance of (51) depends on its own pole and the shared cart acceleration. |

Section 2 and figure 1 now state the midpoint property for a uniform pole. Sections 3.7.1, 3.8, and 5.1 make the rolling, collision, and damping assumptions explicit. One- and three-pole numerical checks satisfied the balances and the mechanical power identity to floating-point precision.

### F25 Diagram Term Trace

| Balance | Diagram check |
| --- | --- |
| Combined horizontal balance (12) | Figure 2 shows the rightward applied force $f$, the cart inertial force $-m_c\ddot x$ at C, and the pole inertial force $\mathbf{F}^i_G$ at G. Its horizontal component is (10). The two weights and the track reaction are vertical. |
| Combined vertical balance (22) | Figure 2 shows the upward track reaction $N_c$, both downward weights totalling $m_{\mathrm{tot}}g$, and the pole inertial force with vertical component (11). The cart inertial force is horizontal. The inset shows the opposite hinge forces as a pair internal to the combined system. |
| Pole moment balance (13)–(18) | In figure 3 the distance from P to G is $r$. The downward weight gives $M_g<0$ about P in the drawn position. The up-and-left inertial force gives $M_G>0$ about P. The separate clockwise body inertial moment $M_i$ is negative in this example. The force $-\mathbf{N}_P$ acts at P and contributes zero moment about P. |
| Isolated pole force balances (28)–(30) | Figure 3 shows the cart-on-pole force $-\mathbf{N}_P$, the pole weight $mg$, and $\mathbf{F}^i_G$. Equations (28) and (29) solve for the components of the opposite pole-on-cart force $\mathbf{N}_P$ shown in figure 2's inset. Equation (30) gives its magnitude, which is the same for either member of the pair. |

The trace passed. Figure 2 depicts the external track through the reaction arrow $N_c$, with the track line removed from inside the system boundary. Both SVGs were rendered in Chrome and checked against their captions, HTML alternative text, and equation signs.

Figures 2 and 3 use default superscript positioning for $\mathbf{F}^i_G$. The same small relative offset brings the subscript G back beneath the i in both figures.

The remaining checks are the direct substitution into (39) (F28) and the route-callout layout. Check the layout after any resulting article edits.
