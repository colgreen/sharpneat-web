# Cart-pole article review plan, 30 November 2026

## Overall assessment

The [article](../../public/research/cart-pole/cart-pole-equations.html) gives a motivated sixth-form maths student a workable route from the physical model to a simulation. The sequence is sound. Find the centre of mass’s acceleration, write one horizontal balance for the whole system and one moment balance for each pole, then solve for the cart acceleration first. Figures 1–4 support that sequence, particularly where the pivot forces cancel for the combined system and where taking moments about the pivot eliminates the hinge force.

The review found no error in the recommended equations (48)–(51). The main teaching gap is the first use of the two sign conventions together. The Euler instructions are complete. The Runge–Kutta instructions assume the reader knows how to construct the stages.

## Baseline and status

- Reviewed revision `fc5dda061bb3fda53759aa8ae44439c1daec03e5` on `task/cart-pole-derivation-review`. The worktree was clean at the start and end of the review.
- Read [AGENTS.md](../../AGENTS.md), [Lode Working](../../lode-working.md), the [memory summary](../summary.md), and the [memory map](../map.md). Formed an assessment by reading the article in order before consulting the [detailed cart-pole notes](../cart-pole-equations.md).
- Audience assumes basic algebra, calculus, trigonometry, and summation notation, with little prior mechanics. Preserve the existing static HTML/CSS structure.
- Findings 1–4 and 6 are complete. Finding 5 awaits publication of the verified companion revision. Agree on each focused change with the user before editing, then verify it before moving to the next finding.

## Prioritized findings

### 1. Put the signed moment law beside Figure 3

**Where.** [§2.1, Figure 3](../../public/research/cart-pole/cart-pole-equations.html#mechanics), and §3.5, equation (16).

**Consequence.** Section 2.1 says that the net external moment about G equals $J$ times the angular acceleration. The scalar $\ddot\theta$ is clockwise-positive, while moments are anticlockwise-positive. A student reading the statement as a scalar equation gets the wrong sign until §3.5 resolves it.

**Proposed correction.** State $\sum M_G^{\mathrm{ext}}=-J\ddot\theta$ in §2.1. Use the Figure 3 example to connect this law with the opposing body inertial moment in equation (16).

**Verification.** The hinge force in Figure 3 gives a positive moment about G, so $\ddot\theta<0$ and $M_{\mathrm{body}}=J\ddot\theta<0$. Check that a reader can reach both signs using §2.1 and the figure.

**Completed.** Section 2.1 now gives the signed form of Newton's second law about G and connects the cancelling body inertial moment to (16). Figure 3's caption takes moments about G, explains why the weight and inertial force through G contribute zero moment there, and derives both negative signs from the positive hinge-force moment. The SVG geometry confirms the positive moment, and its dashed clockwise arrow agrees with the negative $M_{\mathrm{body}}$. The upright subscript labels the body inertial moment and leaves $i$ as the pole index.

### 2. State what keeps the cart on the track

**Where.** [§2](../../public/research/cart-pole/cart-pole-equations.html#physicalModel), [§5.1](../../public/research/cart-pole/cart-pole-equations.html#assumptions), and [§3.7.1, equations (21)–(23)](../../public/research/cart-pole/cart-pole-equations.html#cartFrictionModels).

**Consequence.** The main model constrains the cart to horizontal translation. The optional Coulomb model describes a track that can only push upward. A reader following the recommended equations can calculate accelerations for a state in which an ordinary track would lose contact.

**Proposed correction.** Specify in §2 whether the main model assumes a captive guide that can supply a downward reaction or assumes continued contact with an ordinary track. Tie that choice to the contact condition in §3.7.1.

**Verification.** With Table 4’s parameters and an upright pole at $\dot\theta=16\,\mathrm{rad/s}$, (22) gives $N_c=-2.02\,\mathrm N$. Confirm that the proposed wording explains this state and the $N_c=0$ boundary.

**Completed.** The user confirmed that the original intention was a cart heavy enough to stay in contact over the intended motions, then chose to state the more general constraint. Sections 2 and 5.1 now require horizontal cart motion at a fixed height. Section 2 uses a sufficiently heavy cart and a guide holding the cart against the track as examples of how this constraint could be realised in practice. Section 3.7.1 explains the contact check for support from below. Using the parameters in Table 4, (22) gives zero normal load at about $14.68\,\mathrm{rad/s}$ for an upright pole and a required reaction of $-2.02\,\mathrm N$ at $16\,\mathrm{rad/s}$, which would cause lift-off on an ordinary track.

### 3. Make the integration reading routes implementable

**Where.** §1 reading routes and [§6.3](../../public/research/cart-pole/cart-pole-equations.html#integrationProcedure).

**Consequence.** Both main routes jump directly to §6.3. The Euler update is complete, but the RK2 and RK4 paragraphs describe force evaluation without giving the stage times, trial states, or weights.

**Proposed correction.** Keep the direct route for Euler and give readers a precise reference or compact stage recipe for Heun and classical RK4. Use one applied force per timestep, held constant throughout its stages.

**Verification.** Implement one step from the material on each route. With Table 4’s initial state, an Euler step of $0.001\,\mathrm s$ leaves the angle unchanged and sets angular velocity to $0.0147\,\mathrm{rad/s}$. Compare each Runge–Kutta step with the corresponding companion implementation for a held force.

**Completed.** Section 6.3 gives the full Euler update and adds the trial states and weights for Heun and classical RK4. At the user's direction, the applied force is chosen once per timestep and held throughout its stages. The first Table 4 Euler step at $0.001\,\mathrm s$ leaves the angle at $\pi/2$ and gives angular velocity $0.0147\,\mathrm{rad/s}$. An independent implementation of the three recipes matched the compiled local C# companion source for one and two poles across 18 updates, including nonzero forces that change at timestep boundaries.

### 4. Describe Table 5 as a search using candidate step ends

**Where.** [§6](../../public/research/cart-pole/cart-pole-equations.html#integration), specifically §6.2 and Table 5.

**Consequence.** The caption states the sampling rule, but the lead-in’s question about how large a timestep can be suggests a global maximum. The doubling and binary search establishes a passing count next to a failing count. The comparison measures the unwrapped pole angle at candidate step ends using the interpolated RK4 reference.

**Proposed correction.** Say in the lead-in that the table reports passing timesteps found by the search. Keep the sample times, angle metric, reference interpolation, and strict tolerance explicit.

**Verification.** Reproduce the passing counts and their adjacent failures. The independent rerun gave the following maximum absolute angle differences in radians.

| Method | Passing steps | Passing error | Adjacent coarser steps | Failing error |
| --- | ---: | ---: | ---: | ---: |
| RK4 | 168 | 0.00969373 | 167 | 0.01000994 |
| Heun | 1,053 | 0.00999880 | 1,052 | 0.01001151 |
| Euler | 1,203,384 | 0.0099999965 | 1,203,383 | 0.0100000048 |

All six classifications held against an RK4 reference using a $5\,\mu\mathrm s$ step. An exhaustive check of coarser counts found no other passes for RK4 or Heun. Euler’s global threshold remains unverified.

**Completed.** The Table 5 lead-in now reports the passing timesteps found by the search. A fresh run using the published parameters, unwrapped pole angles, and linear reference interpolation reproduced all three passing counts and their adjacent coarser failures. All six classifications also held against the finer $5\,\mu\mathrm s$ RK4 reference.

### 5. Give Table 5 a reproducible companion entry point

**Where.** §6.2, Table 5, §6.4, and [companion repository [6]](https://github.com/colgreen/cartpole-physics).

**Consequence.** The local companion console’s `--analyse` output labels its older endpoint-only search “Table 5” and reports 426 Heun steps. The current article’s every-step search reports 1,053. The same command also reproduces the current §6.4 precision values, so a reader can encounter both result sets in one run.

**Proposed correction.** Link to a versioned runner or script for the current Table 5 and label the older output by its endpoint metric.

**Verification.** From a fresh checkout of the documented revision, confirm that the current command prints all three published passing counts and adjacent failures. The mismatch was confirmed by reading and running `src/CartPoleConsole/PaperAnalysis.cs` in the local companion checkout at `a761c4c`. The public checkout was outside that verification.

Before the user pushed the two companion commits, the local checkout at `a761c4c` was two commits ahead of its last-fetched `origin/main` (`3ccea53`). The tracked revision has no `PaperAnalysis.cs`. A rerun of the local .NET 10 console confirmed the 426-step Heun endpoint result and the section 6.4 precision figures.

Companion commit `33e1f7d7de5d687b2e76be3f9c40690b53bf2575` on `task/table5-reproduction` adds `--table5` and labels the legacy analysis by its endpoint metric. The documented command passed in a fresh local .NET 10 checkout. It reproduced passing counts 168, 1,053, and 1,203,384, alongside failures at 167, 1,052, and 1,203,383. The legacy command still reproduced the 426-step Heun endpoint result and the section 6.4 precision comparison. The remaining work is to publish the companion commit and verify the paper's link to its reproduction instructions.

### 6. Explain the scope of the historical timestep comparisons

**Where.** The numerical integration paragraphs in [Appendix D](../../public/research/cart-pole/cart-pole-equations.html#appendixD) and [Appendix E](../../public/research/cart-pole/cart-pole-equations.html#appendixE), and reference [5].

**Consequence.** The appendices explain the notation, friction models, and gravity signs clearly. Their numerical integration notes put the historical $0.02\,\mathrm s$ Euler step beside Table 5 with little context. Barto’s controlled trials began upright and ended on angle or track-limit failure. The current experiment starts horizontal, applies zero force, and compares pole angle over 15 seconds.

**Proposed correction.** State that difference where the historical timesteps are quoted. In reference [5], link directly to the proceedings chapter and label the IEEE item as a related publication.

**Verification.** Check the wording against Barto’s trial protocol and Wieland’s Tables 1–2 and integration note. Open the reference links and confirm that they identify the intended publications. [Barto et al.](https://www.derongliu.org/adp/adp-cdrom/refs/barto19830834.pdf) · [Wieland’s proceedings chapter](https://doi.org/10.1016/B978-1-4832-1448-1.50015-9)

**Completed.** Appendix D gives the starting state and failure limits for Barto et al.'s balancing trials and describes the conditions used for Table 5. Appendix E states Wieland's basic fitness measure and angle cutoff. The paragraphs were checked against Barto et al.'s section IX and appendix and Wieland's pp. 95 and 100-101. The two DOI records identify the proceedings chapter and the related IEEE conference paper in reference [5].

## Checks completed and limits

- Independently derived the balances from kinetic and gravitational potential energy. Checked dimensions, force and moment signs, and damping power. Compared (48)–(51) with a direct simultaneous solve over 1,600 states with one, two, four, and eight poles.
- Checked upright and hanging equilibria, horizontal release, initial tilt under a rightward push, the $J=0$ point-mass limit in the general equations, and reduction from multiple poles to one.
- Traced the SVG geometry and force labels to the balances, inspected the published plots, and resolved all 43 internal fragment links. Browser layout was outside this pass.
- Reproduced the reported Figure 5 Euler energy gains of about 0.13 J and 0.44 J, the Table 5 results above, and the §6.4 precision differences.
- Checked Barto’s and Wieland’s equations against the primary scans, and confirmed Barto’s gravity correction in the authors’ retrospective. Checked Appendix C’s algebra against the displayed Cannon equations. Cannon’s p. 705 was unavailable for a fresh transcription check. The sources were consulted on 30 November 2026. [Barto, Sutton, and Anderson’s retrospective, p. 44 n. 4](https://www.researchgate.net/publication/347961996_Looking_Back_on_the_Actor-Critic_Architecture)

## Resume

Finish finding 5 after the companion runner is published. Verify the public revision and link Table 5 to its reproduction instructions.
