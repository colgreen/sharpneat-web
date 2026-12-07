# Cart-Pole Equations Top-Down Review Plan (2026-12-06)

Date: 2026-12-06

Target: [cart-pole-equations.html](../../public/research/cart-pole/cart-pole-equations.html) and Figures 1–4

**All five findings are resolved as of 2026-12-07.**

## Goal & Audience

Review the canonical article top-down in the order a motivated sixth-form maths student would read it—assuming basic algebra, calculus, trigonometry, and summation notation, with little prior mechanics—and resolve prioritized pedagogical, notational, diagram, and reading-route issues collaboratively, one finding at a time.

## Files & Context to Read First

- [Constraints](../constraints.md) — sixth-form audience, direct adult voice, small collaborative increments.
- [Decisions](../decisions.md) — durable conventions (`r = PG`, `J` as body inertia about `G`, `m_{\mathrm{tot}}`, positive `g`, clockwise-positive `\theta`/`\dot\theta`/`\ddot\theta` with anticlockwise-positive moments and `\boldsymbol{\omega}=-\dot\theta\hat{\mathbf{z}}`, `\boldsymbol{\alpha}=-\ddot\theta\hat{\mathbf{z}}`, nonsingular cart-first route, `N_c` and `\mathbf{N}_P` reaction directions, Cannon optional notes).
- [Cart-Pole Equations Memory](../cart-pole-equations.md) — established invariants (including preserving `(1)`–`(51)` numbering, Figure 1's `T/R` line styling and `P/C` layout, and explicit bridge steps).

## Independent Verification Baseline (2026-12-06)

Before consulting earlier review records, equations (48)–(49) and the numerical claims in Section 6 were checked independently with a local C# verification run:

- **§6.3 Worked Euler Step:** $\ddot x_0 = +0.975610\,\mathrm{m/s^2}$, $\ddot\theta_0 = -1.463415\,\mathrm{rad/s^2}$, $\dot x_1 = +0.00975610\,\mathrm{m/s}$, $\dot\theta_1 = -0.01463415\,\mathrm{rad/s}$ (matches article).
- **§6.3 Moving-Pole Check:** $\ddot x = +0.640609\,\mathrm{m/s^2}$, $\ddot\theta = +6.502825\,\mathrm{rad/s^2}$ (matches article).
- **Figure 5 Euler Energy Gains ($15\,\mathrm{s}$):** $+0.133487\,\mathrm{J}$ at $\tau=0.005\,\mathrm{s}$ and $+0.439176\,\mathrm{J}$ at $\tau=0.01\,\mathrm{s}$ (matches article's $\sim 0.13\,\mathrm{J}$ and $\sim 0.44\,\mathrm{J}$).
- **Table 5 Reference & Counts:** RK4 at $0.001\,\mathrm{s}$ vs $5\,\mu\mathrm{s}$ differs by at most $7.344\times 10^{-11}\,\mathrm{rad}$. Passing counts and max absolute errors match: RK4 $N=168$ ($0.0096937297$, fails at $N=167$ with $0.0100099418$), RK2/Heun $N=1053$ ($0.0099988001$, fails at $N=1052$ with $0.0100115133$), Euler $N=1203384$ ($0.0099999965$, fails at $N=1203383$ with $0.0100000048$).
- **§6.4 Single vs Double Precision ($0.001\,\mathrm{s}$):** RK2 max abs $1.040\times 10^{-5}\,\mathrm{rad}$ (end $+4.144\times 10^{-6}$), RK4 max abs $4.118\times 10^{-5}\,\mathrm{rad}$ (end $+3.500\times 10^{-5}$), matching the article; Euler showed $7.052\times 10^{-5}\,\mathrm{rad}$ (end $-5.901\times 10^{-5}$) under `(float)Math.Sin` in .NET Framework vs the article's $6.81\times 10^{-5}\,\mathrm{rad}$ from .NET `MathF.Sin`.

---

## Prioritized Findings Checklist

| # | Area | Status |
| --- | --- | --- |
| 1 | Mechanics onboarding, diagram-to-prose alignment, and force imbalance in Figures 2–3 | Resolved (2026-12-06) |
| 2 | Reading-route bypass gaps when jumping to §3.7.3 and §6.3 | Resolved (2026-12-06) |
| 3 | Cross-product machinery and Table 1 symbol hygiene | Resolved (2026-12-07) |
| 4 | Angular units in Table 3, radian benchmarks, and Figure 1 / §3.2 coordinate bridge | Resolved (2026-12-07) |
| 5 | Minor edge-case and implementation polish (§4 interior hinge, §5.1 contact timing, §6.2 reference angle) | Resolved (2026-12-07) |

---

### Finding 1: Mechanics Onboarding, Diagram-to-Prose Alignment, and Force Imbalance in Figures 2–3

- **Status:** Resolved (2026-12-06). The revised Figure 2 label spacing was checked at 540 × 392 pixels and approved.
- **Resolution & Verification:** Reordered §2.1 to present Figure 2 before Figure 3, defined $N_c$ (total upward track support) and $-m_c\ddot x$ in §2.1 and Figure 2's caption, described the depicted $\ddot x>0,\ \ddot\theta<0$ snapshot, added `id="momentsAboutP"` and a $G$-vs-$P$ moment comparison table in §3.5, and updated arrow coordinates in `cart-pole-combined-forces.svg` (`viewBox="0 0 540 392"`) and `cart-pole-isolated-forces.svg` so both diagrams close exactly ($f=(+106,0)$, $N_c=(0,+94)$, $m_c g=(0,-76)$, $mg=(0,-64)$, $-m_c\ddot x=(-60,0)$, $\mathbf{F}^i_G=(-46,+46)$, $-\mathbf{N}_P=(+46,+18)$). Verified valid SVG XML parsing, exact force/moment closure, and `29` unique IDs / `53` internal hrefs with `0` missing targets.
- **Where:**
  - [cart-pole-equations.html](../../public/research/cart-pole/cart-pole-equations.html) §2.1 (lines 223–296) and §3.5 (lines 552–595)
  - [Figure 2 (`cart-pole-combined-forces.svg`)](../../public/research/cart-pole/cart-pole-combined-forces.svg)
  - [Figure 3 (`cart-pole-isolated-forces.svg`)](../../public/research/cart-pole/cart-pole-isolated-forces.svg)
- **Observations & Reader Consequence:**
  1. *Prose/figure ordering and G-vs-P transition:* Section 2.1 discusses Figure 3 first (line 227) and Figure 2 second (line 236), whereas the page displays Figure 2 first and Figure 3 second. Immediately before Figure 3, lines 275–277 prime the reader for taking moments **about $P$** in §3.5, yet Figure 3's caption (lines 290–295) immediately takes moments **about $G$**, and §3.5 (lines 560–568) reuses the same diagram for moments **about $P$**. A sixth-form student with little prior mechanics has to switch moment centres across distant sections without a concise comparison of which terms vanish or remain nonzero at $G$ versus $P$.
  2. *Unintroduced and mixed notation in Figure 2:* Figure 2 introduces $N_c$ (drawn solely under the right wheel of a two-wheeled cart) and $-m_c\ddot x$ before either symbol appears in Table 1 or §2.1 prose ($N_c$ is first defined in prose in optional §3.7.1 at line 907, which both main reading routes skip; $-m_c\ddot x$ first appears in §3.4 at line 515). Figure 2 also mixes positive magnitudes on directional arrows (`mg`, `m_c g`, `N_c`), bold vectors (`\mathbf{F}^i_G`, `\mathbf{N}_P`, `-\mathbf{N}_P`), and a signed scalar (`-m_c\ddot x` on a leftward arrow), inviting sign confusion.
  3. *Figure 3 vertical imbalance and $\mathbf{F}^i_G$ direction:* In `cart-pole-isolated-forces.svg`, the drawn force vectors (in $y$-up coordinates) are $-\mathbf{N}_P = (+72, +32)$, $mg = (0, -54)$, and $\mathbf{F}^i_G = (-62, +58)$. Both $-\mathbf{N}_P$ and $\mathbf{F}^i_G$ point strongly upward ($+32 + 58 - 54 = +36 \neq 0$, with $(\mathbf{F}^i_G)_y$ alone exceeding $mg$), visibly failing vertical dynamic equilibrium. In Figure 2, the drawn arrows sum to $-34$ horizontally and $-34$ vertically, and its inset $\pm\mathbf{N}_P$ arrows (`±58, ∓26`) do not match Figure 3 (`+72, +32`). Moreover, neither §2.1 nor §3.5 explains *why* $\mathbf{F}^i_G$ points up-and-left when $\ddot\theta < 0$: a student told that inertial forces oppose acceleration expects a clockwise tangential inertial force unless told that Figures 2–3 depict a snapshot where strong rightward cart acceleration ($\ddot x > 0$, pushed by $f$) dominates horizontally and inward centripetal acceleration ($r\dot\theta^2\cos\theta$) dominates vertically.
- **Suggested Focused Correction:**
  - Introduce $N_c$ (as the **total** upward track support across the cart, noting why it is drawn schematically at one contact in Figure 2) and the cart inertial force $-m_c\ddot x$ before Figures 2–3 (or in Table 1), and align §2.1's prose order with Figure 2 then Figure 3.
  - Add a compact $G$-vs-$P$ comparison (beside Figure 3 or in §3.5) showing which force/moment lines pass through each point, and briefly explain the physical snapshot shown in Figures 2–3 (rightward push giving $\ddot x > 0$, whipping the leaning, swinging pole anticlockwise with $\ddot\theta < 0$).
  - Adjust arrow components in `cart-pole-isolated-forces.svg` and `cart-pole-combined-forces.svg` so both force polygons close ($\sum\mathbf{F} + \mathbf{F}^i = \mathbf{0}$) and $\pm\mathbf{N}_P$ matches across Figures 2 and 3.
- **Verification:** Recompute SVG vector sums in both diagrams to verify horizontal, vertical, and moment closure; inspect rendered SVGs alongside the prose; confirm every diagram symbol is defined before or at first appearance.
- **Snapshot choice:** Figures 2–3 retain the swinging-pole snapshot with $\dot\theta \neq 0$ and $\mathbf{F}^i_G$ pointing up and left.

---

### Finding 2: Reading-Route Bypass Gaps When Jumping to §3.7.3 and §6.3

- **Status:** Resolved (2026-12-06). Section 3.7.3 now shows the signed horizontal balance and §5.1 explains the fixed-step damping choice. Section 6.3 recommends RK4 or Heun, links to the timestep comparison in Table 5, and gives the single- and multiple-pole state and derivative vectors. Both reading routes and the §5.2 and §5.3 exits reach the intended destinations. All 54 internal links resolve and all 30 IDs are unique.
- **Where:**
  - [cart-pole-equations.html](../../public/research/cart-pole/cart-pole-equations.html) Reading routes (lines 102–112), §3.7.3 (lines 1155–1182), §5.1 (lines 1836–1859), §5.2 (line 1941), §5.3 (line 2007), and §6.3 (lines 2177–2267)
- **Observations & Reader Consequence:**
  1. *Bypassing §3.7 intro and §§3.7.1–3.7.2 straight to `#frictionEquations` (§3.7.3):* Both main reading routes jump from §3.6 to line 1155, skipping the §3.7 opening that introduces $F_f$ and $M_f$. Inside §3.7.3, lines 1164–1172 explicitly derive the sign and placement of $M_f$ ($M_G + M_g + M_{\mathrm{body}} + M_f = 0 \implies -M_f$ on the RHS), whereas line 1177 puts $+F_f$ on the RHS without showing the dynamic-equilibrium line $f + F_f - m_c\ddot x + (\mathbf{F}^i_G)_x = 0$ or noting that $F_f$ shares the positive-rightward convention of $f$ (negative when $\dot x > 0$). Readers following the skip route also arrive at §5.1 without a brief reminder of *why* linear damping ($-b_c\dot x$, $b_p\dot\theta$) is adopted over Coulomb friction for fixed-step smooth-ODE integration.
  2. *Bypassing §§6.1–6.2 straight to `#integrationProcedure` (§6.3):* Both reading routes and the closing links of §5.2 and §5.3 send implementers straight to §6.3. Because §§6.1–6.2 were skipped, §6.3 lists Euler, RK2 (Heun), and RK4 side by side without warning that Euler at typical steps ($\sim 0.01\text{–}0.02\,\mathrm{s}$) introduces phase lag and spurious energy gain or recommending RK4 (or RK2) with a back-reference to §6.2 / Table 5. In addition, §6.3's Runge-Kutta block writes only the $N$-pole state vector $\mathbf{s}=(x,\dot x,\theta_1,\dot\theta_1,\ldots,\theta_N,\dot\theta_N)$ (line 2236) without explicitly writing the single-pole case $\mathbf{s}=(x,\dot x,\theta,\dot\theta)$ (unlike the Euler block at line 2191).
- **Suggested Focused Correction:**
  - In §3.7.3, add the intermediate horizontal balance $f + F_f - m_c\ddot x + (\mathbf{F}^i_G)_x = 0$ and explain that $F_f$ is positive rightward (hence negative when $\dot x > 0$), clarifying why $+F_f$ stays with $f$ while $+M_f$ moves as $-M_f$ to the RHS. In §5.1, add one sentence summarizing why smooth linear damping avoids Coulomb discontinuities and acceleration coupling in fixed-step integration.
  - At the start of §6.3, recommend RK4 (or RK2) over Euler for routine simulation and link back to §6.2 / Table 5 for timestep guidance; in "Runge-Kutta Updates", explicitly state the single-pole form $\mathbf{s}=(x,\dot x,\theta,\dot\theta)$ and $\mathbf{D}(\mathbf{s},f_n)=(\dot x,\ddot x,\dot\theta,\ddot\theta)$.
- **Verification:** Follow every link in both Reading Routes and at the ends of §5.2/§5.3 sequentially without reading skipped sections, verifying that friction signs, damping rationale, single-pole RK state shapes, and method guidance are self-contained along each path.

---

### Finding 3: Cross-Product Machinery and Table 1 Symbol Hygiene

- **Status:** Resolved (2026-12-07). Table 1 identifies the positive RT directions, both components of G's track-relative acceleration and the force-diagram symbols. Section 3.5 explains the planar moment rule and identifies the vector from P to G. Appendix A connects its notation to (13). The angular-vector signs remain explicit in Appendix B and the body-moment derivation retains the angular-acceleration sign in (16).
- **Checks performed:** Compared the Table 1 entries with the labels in Figures 1–3 and the derivation. Checked the upright RT directions against (1)–(4), the two force-component signs against (13) and Appendix B, and the position vector against Appendix A. Equation tags are unchanged. All 58 internal links resolve to the intended set of 30 unique IDs.
- **Where:**
  - [cart-pole-equations.html](../../public/research/cart-pole/cart-pole-equations.html) Table 1 (lines 176–220), §3.2 (lines 463–478), §3.5 (lines 574–701), and Appendix A (lines 2374–2380)
- **Observations & Reader Consequence:**
  1. *Unused / mismatched symbols in Table 1:* Table 1 lists $\dot x_G, \ddot x_G$ (line 200), yet $\dot x_G$ is never used anywhere in the article, while $\ddot y_G$ (used in (8), (11), and §3.8 Track Contact) and $N_c, \mathbf{N}_P, \mathbf{F}^i_G, M_{\mathrm{body}}$ (used immediately below in Figures 2–3) are omitted. Table 1 also introduces $\boldsymbol{\omega} = -\dot\theta\hat{\mathbf{z}}$ (line 218) upfront before moments or 3D vectors are motivated, even though $\boldsymbol{\omega}$ is never used in the main derivation (only repeated in Appendix B). Furthermore, Table 1 calls the frame `$xy$` (line 178) while Figure 1's metadata and §§3.1–3.2 refer to `XY`.
  2. *Rotating-frame directions & three names for $\overrightarrow{PG}$:* Table 1 introduces $R, T$ (lines 184–186) without specifying their positive directions ($+R$ from $P$ toward $G$, $+T$ clockwise perpendicular to $PG$), and Figure 1 omits arrowheads on both axes (noting Figure 1's `T/R` line styling is preserved by project decision). Meanwhile, the $P$-to-$G$ vector appears in three forms: $\overrightarrow{PG}$ (line 591), $r\mathbf{1}_R$ (eq (13), line 605), and $\mathbf{r}_{PG}$ (Appendix A, line 2374).
  3. *Cross-product prerequisite jump in §3.5:* Basic sixth-form algebra/calculus/trig readers may not know 3D cross products ($\mathbf{r}\times\mathbf{F}$). Section 3.5 already gives the geometric 2D rule $r_x F_y - r_y F_x$ (lines 582–584), so a brief note before (13) helps readers treat $[\mathbf{r}\times\mathbf{F}]_z$ as shorthand for that 2D moment formula (with Appendix B providing the full vector justification and retaining the Decision-37 $\boldsymbol\omega, \boldsymbol\alpha$ bridge and $r\mathbf{1}_R$ notation).
- **Suggested Focused Correction:**
  - Update Table 1 to replace unused $\dot x_G$ with $\ddot y_G$, define $N_c, \mathbf{N}_P, \mathbf{F}^i_G, M_{\mathrm{body}}$ (or put them in a brief §2.1 symbol summary), state positive directions for $R$ and $T$, align `$xy$` vs `XY`, and note in Conventions that $\boldsymbol\omega, \boldsymbol\alpha$ supply the vector bridge used in §3.5 and Appendix B.
  - In §3.5, state $\overrightarrow{PG} = r\mathbf{1}_R$ explicitly (noting Appendix A writes $\mathbf{r}_{PG}$) and add one clarifying clause before (13) that readers unfamiliar with 3D cross products can read $[\mathbf{r}\times\mathbf{F}]_z$ simply as the 2D signed moment rule $r_x F_y - r_y F_x$ derived in Appendix B.
- **Verification:** Search the HTML for every symbol in Table 1 to confirm zero unused symbols remain and every symbol used in Figures 1–3 and §§3.1–3.5 is defined before or at first appearance; check consistency with Appendices A and B.

---

### Finding 4: Angular Units in Table 3, Radian Benchmarks, and Figure 1 / §3.2 Coordinate Bridge

- **Status:** Resolved (2026-12-07). Tables 1–3 give the four pole orientations in radians and degrees, with SI units for velocities and accelerations. Table 1 explains overdots and identifies the cart-position arrow in Figure 1. Section 3.2 relates the fixed offsets to Figures 1 and 4.
- **Checks performed:** Compared the three angle entries and checked (1)–(2) at all four orientations. Evaluated (50)–(51) for all 16 two-pole combinations of those angles with nonzero velocities, damping and applied force. The horizontal-force and pole-moment residuals were below $3\times10^{-16}$ in SI units. Equation tags and internal links were checked.
- **Where:**
  - [Figure 1 (`cart-pole-model.svg`)](../../public/research/cart-pole/cart-pole-model.svg)
  - [cart-pole-equations.html](../../public/research/cart-pole/cart-pole-equations.html) Table 1 (lines 188–200), §3.1 (lines 311–335), §3.2 (lines 414–426), Table 2 (line 1924), and Table 3 (line 1992)
- **Observations & Reader Consequence:**
  1. *Table 3 omits "in radians":* Tables 1 and 2 specify $\theta$ "in radians", whereas Table 3's entry for $\theta_i$ (line 1992) omits "in radians", and Tables 1–3 list benchmark angles only in degrees (`0°`, `+90°`, `-90°`, `±180°`). An implementer building a multiple-pole simulator from §5.3 and Table 3 lacks a radian reminder for $\sin\theta_i$ and $\cos\theta_i$.
  2. *Overdots and $(d_x, d_y)$ offsets:* Overdots ($\dot x, \ddot x$) appear in Table 1 before being explained as time derivatives in eq (3) (`Newton's notation`, line 332). In §3.2 (lines 415–425), fixed offsets $(d_x, d_y)$ are introduced right after Figure 1—where $P$ sits directly above $C$ ($d_x=0$) and $O$ is level with $P$ ($d_y=0$)—without noting that $d_x=d_y=0$ in Figure 1 whereas multi-pole carts (Figure 4) or track-level origins have nonzero constant offsets. (Also note Figure 1 labels both the horizontal axis and the displacement arrow `x`, while preserving Figure 1's `T/R` line styling and `P/C` layout per project preference.)
- **Suggested Focused Correction:**
  - Add `"in radians"` to Table 3 for $\theta_i$, add radian equivalents ($0$, $\pm\pi/2$, $\pm\pi\,\mathrm{rad}$) alongside degrees in Tables 1–3, and ensure units for rates ($\dot x, \ddot x, \dot\theta, \ddot\theta$) are noted consistently.
  - Note briefly near Table 1 that overdots denote time derivatives ($\dot x = dx/dt$, $\ddot x = d^2x/dt^2$), and add one parenthetical clause in §3.2 noting that Figure 1 sets $d_x=d_y=0$ while multi-pole carts (Figure 4) have nonzero horizontal pivot offsets.
- **Verification:** Check Tables 1–3 side by side for consistent units and radian benchmarks; verify (1)–(2) and (50)–(51) at $\theta_i \in \{-\pi/2, 0, +\pi/2, \pi\}\,\mathrm{rad}$.

---

### Finding 5: Minor Edge-Case and Implementation Polish (§4 Interior Hinge, §5.1 Contact Timing, §6.2 Reference Angle)

- **Status:** Resolved (2026-12-07). The author confirmed that each pole is hinged at its base. Sections 2 and 3.8 state that assumption, and the interior-hinge paragraph was removed from §4. Section 5.1 places the track-contact check after the acceleration calculations at the same state. Section 6.2 identifies the downward vertical in Figures 5–6.
- **Checks performed:** At $r=0$, the $J>0$ factors in (35) cancel to give $m_{\mathrm{tot}}\ddot x=f+F_f$, and (34) gives $J\ddot\theta=-M_f$. Checked the contact sequence against (22) and its multiple-pole extension. Equations (1)–(2) place G directly below P at $\theta=\pi$, consistent with the fall from the $\pi/2$ starting angle in Table 4. All internal links resolve.
- **Where:**
  - [cart-pole-equations.html](../../public/research/cart-pole/cart-pole-equations.html) §4 (lines 1595–1597), §5.1 (lines 1813–1815), and §6.2 (lines 2080–2129)
- **Observations & Reader Consequence:**
  1. *Interior-hinge edge case at $r=0$:* Lines 1595–1597 advise substituting $r = PG$ and $J = mL^2/12$ for a rod "hinged partway along its length", without excluding the midpoint $P=G$ ($r=0$), where $\mathbf{1}_R$ in (13) is undefined and the denominator positivity proofs require $r > 0$.
  2. *Track-contact evaluation order:* Section 5.1 (line 1814) points to the track-contact checks in §3.7.1 (22) and §3.8, both of which depend on $\ddot\theta$ (or $\ddot\theta_i$), without noting that $N_c$ must be evaluated *after* obtaining $\ddot x$ and $\ddot\theta_i$ from (48)–(49) or (50)–(51).
  3. *Downward reference in §6.2:* Figures 5 and 6 oscillate around $\approx 3.14\,\mathrm{rad}$; stating explicitly in §6.2 that the pole swings around the downward vertical $\theta = \pi \approx 3.14\,\mathrm{rad}$ helps readers orient the plots immediately.
- **Suggested Focused Correction:**
  - Clarify "hinged **off-centre** partway along its length ($r = PG > 0$)" in §4 (optionally noting the decoupled midpoint limit $\ddot x = (f+F_f)/m_{\mathrm{tot}}$, $J\ddot\theta = -M_f$).
  - Add one clause in §5.1 noting $N_c$ is evaluated after (48)–(49) / (50)–(51), and note $\theta = \pi \approx 3.14\,\mathrm{rad}$ as the downward vertical in §6.2.
- **Verification:** Check the $r \to 0$ limit in (34)–(35) and verify the evaluation sequence $\ddot x \to \ddot\theta_i \to N_c$ against (22) and §3.8.
