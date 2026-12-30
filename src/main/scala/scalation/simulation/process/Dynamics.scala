//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  John Miller, Casey Bowman
 *  @version 2.0
 *  @date    Tue Feb  4 14:56:34 EST 2020
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    Supports Physics Models for Motion of Vehicles
 */

package scalation
package simulation
package process


import scala.math.{abs, max, min, sqrt}
import scalation.mathstat.*
import scalation.dynamics.*
import Vehicle.*


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Enumeration for selecting the ODE integrator type for IDM dynamics.
 *  Used for experimental comparison of numerical integration methods.
 */
enum IntegratorType:
    case DOPRI5      // Dormand-Prince (4,5) adaptive - O(Δt⁵) - current default
    case RK4         // Classic Runge-Kutta 4th order - O(Δt⁴)
    case RK3         // SSPRK3 - O(Δt³)
    case RK2         // Modified Euler (Explicit Midpoint) - O(Δt²)
    case Heun        // Heun's method (Explicit Trapezoidal) - O(Δt²) - Treiber recommended
    case Euler       // Forward Euler - O(Δt¹) - what SUMO uses
    case butcher     // Butcher 5th order - O(Δt⁵)
    case Ballistic   // Kinematic equations - O(Δt²)
end IntegratorType


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** The `Dynamics` trait supports physics models for the motion of vehicles, e.g.,
 *  car-following models.
 */
trait Dynamics:

    private [process] var disp       = 0.0                          // set initial current displacement to 0
    private [process] var t_disp     = 0.0                          // set initial total displacement to 0
    private [process] var velocity   = v0                           // set initial velocity to v0
    private [process] var o_t_disp   = t_disp                       // set initial old total displacement t_disp
    private [process] var o_velocity = velocity                     // set initial old velocity to velocity
    private [process] var acc        = 0.0                          // set initial acceleration to 0
    private [process] var o_acc      = acc                          // set initial old acceleration acc
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Update the values of the vehicle: velocity, displacement, lane according
     *  to the car-following model being used.
     *  @param motion  the dynamics/physics determining the motion (e.g., car-following model)
     *  @param car     the vehivle to move
 
     */
    def updateV (car: Vehicle, maxDisp: Double): Unit =
//        println (s"Dynamics.updateV: called $car")
        this match
            case GippsDynamics => { GippsDynamics.updateM (car, maxDisp) }
            case KraussDynamics => { KraussDynamics.updateM (car, maxDisp) }
            case _             => { IDMDynamics.updateM (car,  maxDisp) }
    end updateV

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** MOBIL lane-change decision (Treiber & Kesting 2007; Traffic Flow Dynamics 2013),
     *  built on THIS car-following model's own acceleration, so IDM, Gipps and Krauss
     *  each decide with their own physics.  Call it on the model object, e.g.,
     *  `motion.laneChange (car, route)`.  It only decides; `Route.changeLane` moves the car.
     *  Positions are the lane-wide `corridorPos`, which all lanes of a Route share.
     *
     *  Safety:    ã_n ≥ -bSafe                                  (new follower after the cut-in)
     *  Incentive: (ã_c - a_c) + p·[(ã_n - a_n) + (ã_o - a_o)] > Δa_th
     *             c = the car, n = new follower (target lane), o = old follower (current lane)
     *
     *  @param car         the vehicle considering a change (must be in a micro lane)
     *  @param route       the route that owns the lanes
     *  @param politeness  p in [0, 1]: 0 selfish, 1 fully altruistic
     *  @param threshold   Δa_th (m/s²), keeps small gains from causing a change
     *  @param bSafe       largest braking the change may force on the new follower (m/s², positive)
     *  @param bias        keep-right bias (m/s²): moving left (lane - 1, towards lane 0, the
     *                     leftmost lane) needs threshold + bias, moving right needs threshold - bias
     *                     (asymmetric MOBIL); 0.0 gives the symmetric rule
     *  @return -1 (to lane - 1), 0 (stay), +1 (to lane + 1)
     */
    def laneChange (car: Vehicle, route: Route, politeness: Double = 0.5,
                    threshold: Double = 0.2, bSafe: Double = 4.0, bias: Double = 0.3): Int =
        if car.myPathway == null then return 0                      // not in a micro lane (ramp, meso link)

        //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
        //  Find/get the neighbours from the lane lists (lane-wide DLLs, corridorPos frame)
        //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
        val lane     = car.laneID
        val pos      = car.corridorPos                              // the car's position along the lane
        val oldLdr   = car.leader                                   // ahead of the car, current lane
        val oldFol   = car.follower                                 // behind the car, current lane

        val hasLeft  = lane - 1 >= 0                                // lane - 1 exists
        val hasRight = lane + 1 < route.pathway.length              // lane + 1 exists
        val ldrL     = if hasLeft  then route.pathway(lane - 1).leaderAt (pos) else null    // new leader, lane - 1
        val ldrR     = if hasRight then route.pathway(lane + 1).leaderAt (pos) else null    // new leader, lane + 1
        val folL     = if ! hasLeft then null                       // new follower, lane - 1:
                       else if ldrL != null then ldrL.follower      //   the car just behind pos, or
                       else route.pathway(lane - 1).getFirst        //   nobody ahead -> the front car is behind pos
        val folR     = if ! hasRight then null                      // new follower, lane + 1 (same rule)
                       else if ldrR != null then ldrR.follower
                       else route.pathway(lane + 1).getFirst

        //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
        //  Ask for accelerations from THIS car-following model (accelFor -> accelOf).
        //  Why 6 per candidate lane: MOBIL compares the 3 drivers a change affects --
        //  the car, its new follower, its old follower -- each NOW and AFTER the change
        //  (3 drivers x 2 states).  The 3 current-lane values are shared by both sides,
        //  so 9 calls when both sides exist, 6 at an outer lane.
        //  Naming: a_x = now, a_x_t = after the change ("tilde"); c car, n new follower, o old follower.
        //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
        val a_c     = accelFor (car, oldLdr)                        // car, now (current lane)
        val a_o     = accelFor (oldFol, car)                        // old follower, now
        val a_o_t   = accelFor (oldFol, oldLdr)                     // old follower, after the car leaves

        val a_c_tL  = if hasLeft then accelFor (car, ldrL) else 0.0      // car, after moving to lane - 1
        val a_nL    = if hasLeft then accelFor (folL, ldrL) else 0.0     // new follower lane - 1, now
        val a_n_tL  = if hasLeft then accelFor (folL, car) else 0.0      // new follower lane - 1, after the cut-in

        val a_c_tR  = if hasRight then accelFor (car, ldrR) else 0.0     // car, after moving to lane + 1
        val a_nR    = if hasRight then accelFor (folR, ldrR) else 0.0    // new follower lane + 1, now
        val a_n_tR  = if hasRight then accelFor (folR, car) else 0.0     // new follower lane + 1, after the cut-in

        //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
        //  Apply MOBIL (lane-change model, Treiber & Kesting 2007)
        //    safety:    a_n_t >= -bSafe                       (else that side is ruled out)
        //    incentive: (a_c_t - a_c) + p * ((a_n_t - a_n) + (a_o_t - a_o)) > threshold
        //    keep-right (asymmetric): left needs threshold + bias, right needs threshold - bias
        //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
        def score (exists: Boolean, a_c_t: Double, a_n: Double, a_n_t: Double): Double =
            if ! exists || a_n_t < -bSafe then Double.NegativeInfinity
            else (a_c_t - a_c) + politeness * ((a_n_t - a_n) + (a_o_t - a_o))
        end score

        val scoreL = score (hasLeft,  a_c_tL, a_nL, a_n_tL)
        val scoreR = score (hasRight, a_c_tR, a_nR, a_n_tR)

        val marginL = scoreL - (threshold + bias)                   // left must clear the higher bar
        val marginR = scoreR - (threshold - bias)                   // right clears a lower bar

        if marginL > 0.0 && marginL >= marginR then -1              // lane - 1 wins (ties go to lane - 1)
        else if marginR > 0.0 then +1                               // lane + 1
        else 0                                                      // stay
    end laneChange

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Acceleration of `fol` behind `ldr` under THIS car-following model; 0 when there is
     *  no follower.  Dispatches like `updateV`.
     *  @param fol  the following vehicle (may be null)
     *  @param ldr  the vehicle ahead (null = free road)
     */
    private [process] def accelFor (fol: Vehicle, ldr: Vehicle): Double =
        if fol == null then 0.0
        else this match
            case GippsDynamics  => GippsDynamics.accelOf (fol, ldr)
            case KraussDynamics => KraussDynamics.accelOf (fol, ldr)
            case _              => IDMDynamics.accelOf (fol, ldr)
    end accelFor

end Dynamics


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** The `GippsDynamics` object provides equations for the Gipps car-following model.
 *  @see https://en.wikipedia.org/wiki/Gipps%27_model
 */
object GippsDynamics
    extends Dynamics:

    private val debug = debugf ("GippsDynamics", false)              // debug function
    private[process] val easyW = new EasyWriter("simulation", "CalRoute101Model.txt")
    
    /** Integrator type for position update (configurable, default Ballistic) */
    var integratorType: IntegratorType = IntegratorType.Ballistic

    /** Update the vehicle's velocity and position using Gipps' Model.
     *  Position update method is configurable via integratorType.
     *
     * @param car the car/vehicle whose velocity and position is being updated
     */
    def updateM(car: Vehicle, length: Double): Unit =
        val ref = car.myPathNode.ahead
        val car_ahead = if ref != null then ref.elem else null
        val dt = prop("rt")

        // Step 1: compute next velocity using Gipps (discrete rule)
        val v = gipps(car, car_ahead, length) + EPSILON

        // Step 2: update position based on configured integrator type
        val x = integratorType match
            case IntegratorType.Ballistic =>
                // Ballistic: x(t+τ) = x(t) + v(t) * τ
                car.t_disp + car.velocity * dt
            case IntegratorType.butcher =>
                // Butcher 5th order using past velocities
                butcher(car.t_disp, car.velocity, car.o_velocity, dt)
            case _ =>
                // Default to Ballistic for any other type
                car.t_disp + car.velocity * dt

        // Step 3: commit velocity state AFTER position integration
        car.o_velocity = car.velocity
        car.velocity = v

        // Step 4: update displacement (segment-bounded)
        car.o_t_disp = car.t_disp
        val dx = x - car.t_disp

        val new_disp =
            if car.disp + dx <= length then car.disp + dx
            else length

        car.t_disp += new_disp - car.disp
        car.disp = new_disp
    end updateM

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Return the velocity of the vehicle based on Gipps' model for a vehicle and its predecessor.
     *  @param cn  the current vehicle
     *  @param cp  the predecessor of the current vehicle
     */
    // FIX: DLL 'ahead' tracks insertion order, NOT physical position.
    // When cp.segId < cn.segId, the "leader" is actually BEHIND the follower physically.
    // In this case, ignore the phantom leader and use free-flow velocity.
    def gipps (cn: Vehicle, cp: Vehicle, length: Double): Double =
        if cp == null || cp.segId < cn.segId then
            gipps (amax, bmax, len, cn.vmax, cn.t_disp, cn.velocity, cn.t_disp + 1000, cn.vmax, prop("rt"))
        else
            // Leader is in same segment or ahead segment apply car-following
            val cp_r_disp = if cp.segId == cn.segId then cp.disp
                            else length + cp.disp
            gipps (amax, bmax, len, cn.vmax, cn.disp, cn.velocity, cp_r_disp, cp.velocity, prop("rt"))
    end gipps

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Acceleration of `fol` behind `ldr` under Gipps' model, (v_next - v) / rt, in the
     *  lane-wide `corridorPos` frame; negative infinity when the two overlap.
     *  Used by `Dynamics.laneChange`.
     *  @param fol  the following vehicle
     *  @param ldr  the vehicle ahead (null = free road)
     */
    private [process] def accelOf (fol: Vehicle, ldr: Vehicle): Double =
        val rt       = prop("rt")
        val xn       = fol.corridorPos
        val (xp, vp) = if ldr == null then (xn + 1000.0, fol.vmax) else (ldr.corridorPos, ldr.velocity)
        if xp - xn - len <= 0.0 then Double.NegativeInfinity
        else (gipps (amax, bmax, len, fol.vmax, xn, fol.velocity, xp, vp, rt) - fol.velocity) / rt
    end accelOf
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    /** Return the velocity of the vehicle based on Gipps' model.
     *
     * @param an the max acceleration of drivers
     * @param bn the max deceleration of drivers (may be negative)
     * @param sp the size of vehicles
     * @param Vn the desired velocity of driver n
     * @param xn the current position of driver n
     * @param vn the current velocity of driver n
     * @param xp the current position of the predecessor (ahead)
     * @param vp the current velocity of the predecessor
     * @param rt the reaction time of drivers
     */
    private def gipps(an: Double, bn: Double, sp: Double, Vn: Double, xn: Double,
                      vn: Double, xp: Double, vp: Double, rt: Double): Double =
        // --------------- Parameters ---------------------
        val b = abs(bn) // use positive magnitude of deceleration
        val b_hat = b * 1.8 // expected braking ability of leader (default 0.8×b)   b_hat >= b

        // --------------- Free-flow branch ---------------
        // v_free = v_n + 2.5 * a_n * τ * (1 - v_n/V_n) * sqrt(0.025 + v_n/V_n)
        val free = vn + (2.5 * an * rt * (1.0 - vn / Vn)) * sqrt(0.025 + vn / Vn)

        // --------------- Congested (safety) branch -------
        // v_cong = b * τ + sqrt(b^2 * τ^2 - b[2(gap) - v_nτ - v_p^2/b̂])
        val gap = xp - sp - xn                                          // effective front-to-front gap
        val phi = 2.0 * gap - (vn * rt) - (vp * vp / b_hat)             // safety term inside brackets

        // When phi >= 0, spacing is large enough that braking constraint is inactive.
        // In that case, use free-flow velocity directly (skip sqrt computation).
        if phi >= 0.0 then return free

        // Otherwise, apply the congested/safety branch.
        val inner_exp = (b * b * rt * rt) - b * phi // value inside sqrt
        val cong = (b * rt) + sqrt(max(0.0, inner_exp)) // braking (congested) velocity
        min(free, cong)
    end gipps


end GippsDynamics



object KraussDynamics
    extends Dynamics:

    private val debug = debugf("KraussDynamics", false)
    
    /** Krauss stochastic imperfection magnitude (m/s)
     *  Must be small relative to amax*tau to allow net acceleration
     */
    private val sigma = 0.2
    
    /** Uniform random variate for stochastic noise */
    private val noiseRV = scalation.random.Uniform(0.0, sigma)
    
    /** Integrator type for position update (configurable, default Ballistic) */
    var integratorType: IntegratorType = IntegratorType.Ballistic

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Update the vehicle's velocity and position using Krauss Model.
     *  Position update method is configurable via integratorType.
     *  @param car    the vehicle to update
     *  @param length the segment length
     */
    def updateM(car: Vehicle, length: Double): Unit =
        val ref = car.myPathNode.ahead
        val car_ahead = if ref != null then ref.elem else null
        val dt = prop("rt")

        // Compute leader position and velocity
        val (xp, vp): (Double, Double) =
            if car_ahead == null || car_ahead.segId < car.segId then
                (car.disp + 1000.0, car.vmax)  // phantom leader (free flow)
            else if car_ahead.segId == car.segId then
                (car_ahead.disp, car_ahead.velocity)
            else
                (length + car_ahead.disp, car_ahead.velocity)

        // Step 1: Compute next velocity using Krauss
        val v_new = krauss(
            amax, bmax, len, car.vmax,
            car.disp, car.velocity,
            xp, vp, dt, s
        )

        // Step 2: Position update based on configured integrator type
        val x_new = integratorType match
            case IntegratorType.Ballistic =>
                car.t_disp + car.velocity * dt
            case IntegratorType.butcher =>
                butcher(car.t_disp, car.velocity, car.o_velocity, dt)
            case _ =>
                car.t_disp + car.velocity * dt

        // Step 3: Commit velocity state AFTER position update
        car.o_velocity = car.velocity
        car.velocity = v_new

        // Step 4: Segment-bounded displacement update
        car.o_t_disp = car.t_disp
        val dx = x_new - car.t_disp
        val new_disp = if car.disp + dx <= length then car.disp + dx else length

        car.t_disp += new_disp - car.disp
        car.disp = new_disp
    end updateM

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Compute next velocity using Krauss car-following model.
     *  Safety is enforced BEFORE stochastic noise is applied.
     *
     *  @param an  max acceleration
     *  @param bn  max deceleration (negative)
     *  @param sp  vehicle length
     *  @param Vn  desired speed
     *  @param xn  follower position
     *  @param vn  follower velocity
     *  @param xp  leader position
     *  @param vp  leader velocity
     *  @param rt  reaction time (timestep)
     *  @param s0  minimum spacing
     */
    private def krauss(an: Double, bn: Double, sp: Double, Vn: Double,
                       xn: Double, vn: Double, xp: Double, vp: Double,
                       rt: Double, s0: Double): Double =
        val b = abs(bn)

        // Netto gap (front-to-rear)
        val gap = xp - xn - sp
        if gap <= 0.0 then return 0.0  // collision avoidance

        // Krauss safe speed: v_safe = sqrt(v_leader^2 + 2*b*(gap - s0))
        val inner = vp * vp + 2.0 * b * (gap - s0)
        val v_safe = sqrt(max(0.0, inner))

        // Acceleration constraint: v_cap = v + a_max * tau
        val v_cap = vn + an * rt

        // Desired speed constraint
        val v_des = Vn

        // Deterministic candidate (minimum of all constraints)
        val v_star = min(v_des, min(v_safe, v_cap))

        // Stochastic imperfection applied AFTER safety
        val eps = noiseRV.gen
        max(0.0, v_star - eps)
    end krauss

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Acceleration of `fol` behind `ldr` under the Krauss model, (v_next - v) / rt, in the
     *  lane-wide `corridorPos` frame; negative infinity when the two overlap.
     *  Note: `krauss` includes its random imperfection, so each call draws from `noiseRV`.
     *  Used by `Dynamics.laneChange`.
     *  @param fol  the following vehicle
     *  @param ldr  the vehicle ahead (null = free road)
     */
    private [process] def accelOf (fol: Vehicle, ldr: Vehicle): Double =
        val rt       = prop("rt")
        val xn       = fol.corridorPos
        val (xp, vp) = if ldr == null then (xn + 1000.0, fol.vmax) else (ldr.corridorPos, ldr.velocity)
        if xp - xn - len <= 0.0 then Double.NegativeInfinity
        else (krauss (amax, bmax, len, fol.vmax, xn, fol.velocity, xp, vp, rt, s) - fol.velocity) / rt
    end accelOf

end KraussDynamics    
    

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** The `IDMDynamics` object provides equations for the Intelligent Driver Model (IDM)
 *  car-following model.
 *  @see https://en.wikipedia.org/wiki/Intelligent_driver_model
 */

object IDMDynamics
    extends Dynamics:

    private val debug = debugf ("IDMDynamics", true)                // debug function

    private val FREERANGE = 150.0

    /** Configurable integrator type for ODE solving - default Ballistic */
    var integratorType: IntegratorType = IntegratorType.Ballistic

    /** Flag to print integrator type only once per simulation run */
    private var integratorPrinted: Boolean = false

    /** Reset the print flag - call this before each new simulation */
    def resetIntegratorPrintFlag(): Unit = integratorPrinted = false



    /**
     *  @param car     the vehicle to update
     *  @param length  the segment length
     */
    def updateM(car: Vehicle, length: Double): Unit =
        val car_ahead = car.leader                              // one hop in the lane's list
        val dt = rt

        // Gap to the leader, in `corridorPos` -- a frame shared by every vehicle
        // in the lane.  t_disp counts from each vehicle's own origin and cannot
        // be differenced across a merge.  NaN means there is no leader at all.
        // A leader in the list always HAS a position (see `Pathway.addToAlist`),
        // so `corridorPos` is read unguarded.
        val spacing: Double =
            if car_ahead == null then
                // No pairing this tick, so the next one counts as fresh.
                car.o_leaderLabel = ""
                car.o_spacing     = Double.NaN
                Double.NaN
            else
                car_ahead.corridorPos - car.corridorPos

        // Zipper yield: the merging car at the lane end counts as a stopped leader while it is ahead
        val yieldGap = if car.yieldTo != null then car.yieldTo.corridorPos - car.corridorPos else Double.NaN
        val useYield = yieldGap > 0.0 && (spacing.isNaN || yieldGap < spacing)

        if !spacing.isNaN then

            // ── DIAG (temporary) ────────────────────────────────────────
            // INVARIANT: the list is ordered by position, so a leader is
            // never behind its follower.  Print only the tick where spacing
            // FIRST goes negative -- printing every tick after that says
            // nothing new and buries the one line that matters.
            //
            // Reading it: spacing cannot walk from positive to negative,
            // because the clamp in STEP 7 pins a tracked follower `len`
            // behind its leader, and at rt = 0.5 s a car covers ~15 m, far
            // short of FREERANGE.  So a flip is discontinuous, and which
            // kind it is tells us where to look:
            //   LEADER CHANGED             -> a splice or removal re-paired
            //                                 this car; an insert is wrong
            //   same leader, prev small    -> the pair drove through each
            //                                 other; the STEP 7 clamp leaks
            //   same leader, prev > 150    -> a corridorPos jumped; check
            //                                 the cumLen dump for pixels
            // NaN starts the run, and !(NaN < 0.0) is true, so a pairing
            // that is negative on its very first tick also fires here.
            val flipped = spacing < 0.0 && !(car.o_spacing < 0.0)
            if flipped then
                val repaired = car_ahead.displayLabel != car.o_leaderLabel
                val verdict  = if repaired then "LEADER CHANGED" else "same leader"
                val prevLdr  = if car.o_leaderLabel.isEmpty then "<none>" else car.o_leaderLabel
                val lens     = if car.myPathway != null then car.myPathway.cumLen.mkString(", ")
                               else "<no pathway>"
                println (f"[flip] ${car.displayLabel}%-14s lane=${car.laneID}%d  $verdict")
                println (f"   prev: ldr=$prevLdr%-14s spacing=${car.o_spacing}%9.1f")
                println (f"   now : ldr=${car_ahead.displayLabel}%-14s spacing=${spacing}%9.1f")
                println (f"   me  : seg=${car.segId}%2d disp=${car.disp}%8.1f " +
                         f"pos=${car.corridorPos}%9.1f v=${car.velocity}%5.1f vmax=${car.vmax}%5.1f")
                println (f"   ldr : seg=${car_ahead.segId}%2d disp=${car_ahead.disp}%8.1f " +
                         f"pos=${car_ahead.corridorPos}%9.1f v=${car_ahead.velocity}%5.1f")
                println (s"   cumLen=[$lens]")
            end if

            car.o_leaderLabel = car_ahead.displayLabel
            car.o_spacing     = spacing
            // ── end DIAG ────────────────────────────────────────────────
        end if

        // A leader BEHIND its follower is not an open road.  It used to share the
        // free-flow branch with `spacing > FREERANGE`, which handed the car a
        // leader 1000 m ahead and let it accelerate straight through the real
        // one -- so a fractional overlap became a permanent overtake that could
        // never recover, since the gap only grew more negative.  Hold instead.
        val blocked = spacing < 0.0                                 // false when NaN

        // Snapshot leader state (frozen during integration).  The leader is
        // placed `spacing` ahead on the follower's own t_disp scale, so the
        // integrator is unaffected by the change of frame.
        val (x_leader, v_leader): (Double, Double) =                // leader's (position, velocity)
            if useYield then
                (car.t_disp + yieldGap, 0.0)                        // stopped: the waiting car does not move
            else if spacing.isNaN || spacing > FREERANGE then
                (car.t_disp + 1000.0, car.velocity)                 // no leader, or far ahead: free-flow
            else
                (car.t_disp + spacing, car_ahead.velocity)          // real leader, true spacing

        // STEP 2: Save old state for history tracking
        // ─────────────────────────────────────────────────────────────────────────
        val v_old = car.velocity
        val x_old = car.t_disp

        /**
         * @param x_n  Current position of driver n (from ODE solver trial values, NOT car.t_disp)
         * @param v_n  Current velocity of driver n (from ODE solver trial values, NOT car.velocity)
         * @return     IDM acceleration clamped to physical bounds [-bmax, amax]
        */
        def idmAccel(x_n: Double, v_n: Double): Double =
            val b = abs(bmax)

            // Leader behind: brake, never accelerate.  IDM has no defined answer
            // here -- its gap term is (ss / Δx)^2 with Δx = xp - xn - sp, so a
            // negative Δx is squared back into a plausible-looking number and a
            // zero Δx gives Infinity, which the guard below turns into 0.0 (coast).
            // Neither is braking.  Short-circuit instead of feeding it garbage.
            if blocked then return -b

            // Call existing iDM with snapshotted leader state
            // iDM(an, bn, sp, Vn, xn, vn, xp, vp, T, s0, del)
            var a = iDM(amax, b, len, car.vmax, x_n, v_n,
                        x_leader, v_leader, T, s, del)

            // Clamp acceleration to physical bounds
            if a.isNaN || a.isInfinity then a = 0.0
            if a < -b then a = -b
            if a > amax then a = amax
            a
        end idmAccel

        // Array of derivative functions: [dx/dt, dv/dt]
        // dx/dt = v (velocity)         returned directly from state vector
        // dv/dt = a (IDM acceleration) returned by idmAccel helper function
        val odes: Array[DerivativeV] = Array(
            (t: Double, y: VectorD) => y(1),                    // dx/dt = v (velocity)
            (t: Double, y: VectorD) => idmAccel(y(0), y(1))     // dv/dt = a (IDM acceleration)
        )

        // ─────────────────────────────────────────────────────────────────────────
        // STEP 4: Solve the coupled system with selected integrator
        // ─────────────────────────────────────────────────────────────────────────
        val y0 = VectorD(car.t_disp, car.velocity)                      // initial state [x(t), v(t)]

        // Print integrator type ONCE per simulation (from inside updateM, not from caller)
        if !integratorPrinted then
            println(s"[IDMDynamics.updateM] INTEGRATOR IN USE: $integratorType")
            integratorPrinted = true

        // Select integrator based on integratorType setting
        val y1: VectorD = integratorType match
            case IntegratorType.DOPRI5    => DormandPrince.integrateVV(odes, y0, dt)
            case IntegratorType.RK4       => RungeKutta2.rk4.integrateVV(odes, y0, dt)
            case IntegratorType.RK3       => RungeKutta2.rk3.integrateVV(odes, y0, dt)
            case IntegratorType.RK2       => RungeKutta2.rk2.integrateVV(odes, y0, dt)
            case IntegratorType.Heun      => RungeKutta2.heun.integrateVV(odes, y0, dt)
            case IntegratorType.Euler     => RungeKutta2.euler.integrateVV(odes, y0, dt)
            case IntegratorType.butcher   =>
                // Butcher's 5th-order method (J.C. Butcher) - a quadrature rule using historical samples.
                // Apply twice: once for velocity (using acceleration history), once for position (using velocity history).
                // This maintains 5th-order accuracy for BOTH state variables.
                
                // Step 1: Velocity via Butcher using acceleration history: a(t), a(t−τ)
                // v(t+τ) = v(t) + (1/90)(7k1 + 32k3 + 12k4 + 32k5 + 7k6)τ  where k's interpolate a(t-τ) to a(t)
                val a_idm = idmAccel(car.t_disp, car.velocity)        // a(t) from IDM
                val v_new_b = Vehicle.butcher(
                    car.velocity,    // v(t)   - current velocity
                    a_idm,           // a(t)   - current acceleration
                    car.o_acc,       // a(t−τ) - previous acceleration
                    dt
                )
                
                // Step 2: Position via Butcher using velocity history: v(t), v(t−τ)
                // x(t+τ) = x(t) + (1/90)(7k1 + 32k3 + 12k4 + 32k5 + 7k6)τ  where k's interpolate v(t-τ) to v(t)
                val x_new_b = Vehicle.butcher(
                    car.t_disp,      // x(t)   - current position
                    car.velocity,    // v(t)   - current velocity
                    car.o_velocity,  // v(t−τ) - previous velocity
                    dt
                )
                VectorD(x_new_b, v_new_b)
            case IntegratorType.Ballistic =>
                // Ballistic: compute IDM acceleration once, then kinematic update.
                // A car that reaches v = 0 inside the step stops THERE and stays --
                // the full kinematic term would carry it past the stopping point and
                // backwards.  At v = 0 and a = -bmax that is 0.5*(-2.0)*0.25 = -0.25 m
                // per tick, every tick, with nothing to stop it: the car reverses away
                // from its leader until its own follower reads a negative gap.
                val a_idm  = idmAccel(car.t_disp, car.velocity)
                val v_ball = car.velocity + a_idm * dt              // v(t + dt)
                val x_ball =
                    if v_ball < 0.0 && a_idm < 0.0 then
                        // stops mid-step: travel only the stopping distance v^2/(2|a|)
                        car.t_disp + (car.velocity * car.velocity) / (2.0 * abs (a_idm))
                    else
                        car.t_disp + car.velocity * dt + 0.5 * a_idm * dt * dt
                VectorD(x_ball, max (0.0, v_ball))     // never hand back a negative velocity

        // ─────────────────────────────────────────────────────────────────────────
        // STEP 5: Extract and clamp results
        // ─────────────────────────────────────────────────────────────────────────
        val x_new = y1(0)                                                 // new position x(t + dt)
        var v_new = y1(1)                                                 // new velocity v(t + dt)

        // Physical constraints: velocity must be non-negative and bounded
        if v_new < 0.0 then v_new = 0.0                                 // no backward motion
        if v_new > car.vmax then v_new = car.vmax                       // respect max speed

        // Back-calculate acceleration for state storage
        val a = (v_new - v_old) / dt                                    // average acceleration over dt

        // ─────────────────────────────────────────────────────────────────────────
        // STEP 6: Update vehicle state
        // ─────────────────────────────────────────────────────────────────────────
        car.o_acc      = car.acc                                        // save old acceleration
        car.acc        = a                                              // update acceleration
        car.o_velocity = v_old                                          // save old velocity
        car.velocity   = v_new                                          // update velocity
        car.o_t_disp   = x_old                                          // save old position

        // ─────────────────────────────────────────────────────────────────────────
        // STEP 7: Segment-bounded, collision-free displacement update
        // ─────────────────────────────────────────────────────────────────────────
        // IDM is collision-free in continuous time, not under a coarse fixed step:
        // with dt = 0.5 s a vehicle covers ~13 m per tick and can step straight
        // through a slowing leader.  Bound the new position so it never reaches
        // the leader's rear bumper.  Inert in the free-flow branches, where
        // x_leader is car.t_disp + 1000.0 and far out of reach.
        var x_safe = x_new
        if (car_ahead != null || useYield) && x_leader - x_safe < len then
            x_safe = max (x_old, x_leader - len)                       // hold, never reach the leader

        // A vehicle never travels backwards, whatever the integrator returned.
        // The clamp above only fires when the car is within `len` of its leader,
        // so it cannot catch a reversal -- reversing moves the car AWAY from the
        // leader, where that test is false.  This is the backstop, and it covers
        // every integrator, not just Ballistic.
        x_safe = max (x_old, x_safe)

        val dx = x_safe - x_old                                        // change in position
        val proposed_disp = car.disp + dx                              // proposed new displacement
        val new_disp = if proposed_disp <= length then proposed_disp else length           // clamp to segment length

        car.t_disp += new_disp - car.disp                              // update total position
        car.disp    = new_disp                                         // update displacement on segment

        if useYield && car.yieldWake != null then car.yieldWake ()     // Route checks whether the merge can happen now
    end updateM

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Return the acceleration of the vehicle based on the Intelligent Driver Model
     *  for a vehicle and its predecessor.
     *  @param cn   the current vehicle
     *  @param cp   the predecessor of the current vehicle
     *  @param del  the acceleration exponenent (defualts to 4)
     */
    def iDM (cn: Vehicle, cp: Vehicle, del: Double = 4.0): Double =
        if cp == null then
            iDMFree (amax, cn.velocity, cn.vmax, del)
        else if cp.t_disp - cn.t_disp > FREERANGE then
            iDMFree (amax, cn.velocity, cn.vmax, del)
        else
            iDM (amax, abs(bmax), len, cn.vmax, cn.t_disp, cn.velocity, cp.t_disp, cp.velocity, T, s, del)
    end iDM

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** IDM acceleration of `fol` behind `ldr` in the lane-wide `corridorPos` frame;
     *  free-road acceleration when there is no leader within FREERANGE, negative
     *  infinity when the two overlap.  Used by `Dynamics.laneChange`.
     *  @param fol  the following vehicle
     *  @param ldr  the vehicle ahead (null = free road)
     */
    private [process] def accelOf (fol: Vehicle, ldr: Vehicle): Double =
        val xn = fol.corridorPos
        if ldr == null || ldr.corridorPos - xn > FREERANGE then iDMFree (amax, fol.velocity, fol.vmax, del)
        else if ldr.corridorPos - xn - len <= 0.0 then Double.NegativeInfinity
        else iDM (amax, abs(bmax), len, fol.vmax, xn, fol.velocity, ldr.corridorPos, ldr.velocity, T, s, del)
    end accelOf

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Return the acceleration of the vehicle based on the Intelligent Driver Model.
     *  @param an   the max acceleration of drivers
     *  @param bn   the max deceleration of drivers (negative #)
     *  @param sp   the size of vehicles
     *  @param Vn   the desired velocity of driver n
     *  @param xn   the current position of driver n
     *  @param vn   the current velocity of driver n
     *  @param xp   the current position of the predecessor
     *  @param vp   the current velocity of the predecessor
     *  @param T    the safe min time headway
     *  @param s0   the safe min distance headway
     *  @param del  the acceleration exponenent (defualts to 4)
     */
    private def iDM (an: Double, bn: Double, sp: Double, Vn: Double, xn: Double, vn: Double,
                     xp: Double, vp: Double, T: Double, s0: Double, del: Double): Double =
        val b = abs(bn)             // use positive magnitude of deceleration
        val Δx = xp - xn - sp       // front to rear gap
        val Δv = vn - vp             // approach rate
        val ss = s0 + vn * T + (vn * Δv) / (2.0 * sqrt (an * b))     // desired gap
        an * (1.0 - (vn / Vn) ~^ del - (ss / Δx) ~^ 2.0)            // acceleration
    end iDM

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Return the acceleration of the vehicle based on the Intelligent Driver Model
     *  when there is no predecessor.
     *  @param an   the max acceleration of drivers
     *  @param vn   the current velocity of driver n
     *  @param Vn   the desired velocity of driver n
     *  @param del  the acceleration exponenent (defualts to 4)
     */
    private def iDMFree (an: Double, vn: Double, Vn: Double, del: Double = 4.0): Double =
        an * (1.0 - (vn / Vn) ~^ del)
    end iDMFree

end IDMDynamics
