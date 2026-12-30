

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  John Miller
 *  @version 2.0
 *  @date    Sat Jan 25 19:44:16 EST 2014
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    Route for Modeling Multi-Stage, Multi-Lane Pathway
 */

package scalation
package simulation
package process


import scalation.dynamics.IdmFlux
import scalation.mathstat.VectorD
import scalation.simulation.process.meso.MesoVTransport
import scala.collection.mutable.Map
import scala.math.{abs, max, min}
//import scalation.random.Variate

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** The `Route` class defines a multi-lane route composed of multiple `Pathway`s
 *  running in parallel. Each `Pathway` is a single-lane road that shares the same
 *  `from` (entry), `to` (exit), and intermediate `junc` (junction) components.
 *
 *  @param name     the name of the route
 *  @param numLanes the number of parallel lanes (Pathways)
 *  @param junc     the shared junction components between segments
 *  @param from     the shared starting component (e.g., VSource)
 *  @param to       the shared ending component (e.g., Sink)
 *  @param motion   the dynamics model used for movement
 *  @param isSpeed  whether speed or trip-time is used
 *  @param bend     curvature of the lanes
 *  @param geometry projected centerline shared by the lane pathways
 *  @param segmentGeometry projected centerline for each pathway segment
 *  @param laneGap  pixels between adjacent drawn lanes (default 50, the original spacing)
 *  @param mesoSegs the segments driven mesoscopically (empty = all micro)
 *  @param flowDiagram the IDM equilibrium diagram for the meso segments (required when
 *                  `mesoSegs` is not empty); sets their free-flow speed and capacity
 *  @param drawnSlot the drawing position of each lane, in lane spacings (null = lane i drawn
 *                  at position i); a fraction draws a merge lane close beside its neighbour.
 *                  Drawing only.
 */
class Route (name: String, numLanes: Int, junc: Array[Junction], from: Component, to: Component,
             motion: Dynamics, isSpeed: Boolean = false, bend: Double = 0.0,
             geometry: Array [(Double, Double)] = Array.empty, laneGap: Double = 50.0,
             segmentGeometry: Array [Array [(Double, Double)]] = Array.empty,
             val mesoSegs: Set [Int] = Set.empty, flowDiagram: Option [IdmFlux] = None,
             drawnSlot: Array [Double] = null)
    extends Component ():


    private val debug = debugf("Route", true)     // debug function

    val pathway = Array.ofDim[Pathway](numLanes)      // create array of parallel Pathways
    private val GAP = laneGap  // pixel between lanes
    private val laneShift = new Array [VectorD] (numLanes)   // drawn offset of each lane (shared by micro and meso)

    private def shiftGeometry (points: Array [(Double, Double)], shift: VectorD): Array [(Double, Double)] =
        points.map (point => (point._1 + shift (0), point._2 + shift (1)))
    end shiftGeometry

    for i <- pathway.indices do
        // this for loop draws n amount of pathways based on numLanes. each of these pathways
        //consist of segment called Vtransport.
        // we want a situation where we can make this route draw. (n-1) standard pathway
        // and allow us to configure the last pathway such that that last pathway can
        //mimic the last lane of a highway. it can end and continue  at the same time.
        // something like:
        // -------------|                  |------------------|-------------------|
        val slot  = if drawnSlot != null then drawnSlot(i) else i.toDouble                // drawing position of lane i
        val slots = if drawnSlot != null then drawnSlot.max.floor.toInt + 1 else numLanes  // whole drawing positions
        val physicalLane = slots - 1 - slot  // Reverse: slot 0 → leftmost, last slot → rightmost
        val shift = calcShift2 * ((physicalLane - (slots - 1) / 2.0) * GAP)
        val laneGeometry = geometry.map (p => (p._1 + shift (0), p._2 + shift (1)))
        val laneSegmentGeometry: Array [Array [(Double, Double)]] =
            segmentGeometry.map (points => shiftGeometry (points, shift))
        laneShift(i) = shift
        pathway(i) = new Pathway(s"${name}_$i", junc, from, to, motion, isSpeed, bend,
                                 laneShift = shift, geometry = laneGeometry,
                                 segmentGeometry = laneSegmentGeometry)
        subpart += pathway(i)
    end for

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    //  MESO LANES: one MesoVTransport per lane x meso segment, built here so it
    //  shares the micro lane's ends, drawn offset and length.  null = micro segment.
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    require (mesoSegs.isEmpty || flowDiagram.nonEmpty, s"Route $name: meso segments need a flowDiagram")

    val mesoLink: Array [Array [MesoVTransport]] =
        Array.tabulate (numLanes) { lane =>
            Array.tabulate (pathway(lane).seg.length) { s =>
                if ! mesoSegs.contains (s) then null
                else
                    val fd    = flowDiagram.get
                    val micro = pathway(lane).seg(s)                  // the micro segment it stands for
                    val shift = laneShift(lane)
                    val link  = new MesoVTransport (s"${name}_meso-$s-$lane", micro.from, micro.to,
                                                    fd.v0, fd.q_max * 3600.0,
                                                    shift1 = shift, shift2 = shift,
                                                    flowDiagram = fd)
                    link.length = micro.length                       // same physical length as the micro lane
                    subpart += link
                    link
            }
        }


    initComponent(name, from.at)   // using from.at for the initComponent


    // Cumulative length up to (but not including) each segment
    // segmentOffsets(0) = 0
    // segmentOffsets(1) = seg(0).length
    // segmentOffsets(2) = seg(0).length + seg(1).length
    // etc.
    val segmentOffsets: Array[Double] =
        val n = pathway(0).seg.length  // number of segments (same for all Pathways)
        val offsets = new Array[Double](n + 1)  // array to hold offsets
        offsets(0) = 0.0  // starting offset is 0.0
        for i <- 0 until n do
            offsets(i + 1) = offsets(i) + pathway(0).seg(i).length  // cumulative sum of segment lengths
        end for
        offsets
    end segmentOffsets

    // O(1) helper: convert (segId, disp) → cumulative position
    @inline def toCumulative(segId: Int, disp: Double): Double =
        segmentOffsets(segId) + disp
    end toCumulative

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Return the link a car drives on lane `lane`, segment `seg`: the meso link
     *  if `seg` is a meso segment, else the micro segment.
     */
    def link (lane: Int, seg: Int): TrafficLink =
        if mesoSegs.contains (seg) then mesoLink(lane)(seg) else pathway(lane).seg(seg)
    end link

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Rule 1, SIMPLE lane change (all cars, micro segments): if the car ahead is
     *  slower than 0.1 of my desired speed, try one lane over (inward, or out from
     *  lane 0) when the target lane has a safety-distance gap.  Decides only.
     *  @param car  the vehicle about to drive segment `seg`
     *  @param seg  the segment index
     *  @return the lane to drive `seg` on
     */
    def laneChangeMove (car: Vehicle, seg: Int): Int =
        val lane     = car.laneID
        val carAhead = car.leader                                     // ahead of the car, current lane
        if carAhead != null && carAhead.velocity < 0.1 * car.vmax then
            val target = if lane > 0 then lane - 1 else lane + 1      // inward, or out from lane 0
            if target < pathway.length && gapsClear (car, target, seg) then target else lane
        else lane
    end laneChangeMove

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Rule 2, ramp cars spread inward (micro and meso segments alike): a car that
     *  joined from an on-ramp moves one lane inward whenever the inner lane is faster
     *  than its own and has room; it stops once the inner lane is no faster.
     *  Decides only; the caller makes the move.
     *      micro segment: lane speed = car ahead in that lane,        room = `gapsClear`
     *      meso  segment: lane speed = next link's entry speed,       room = `hasRoom`
     *  @param car  the vehicle about to drive segment `seg`
     *  @param seg  the segment index
     *  @return the lane to drive `seg` on
     */
    def rampLaneMove (car: Vehicle, seg: Int): Int =
        val lane = car.laneID
        if ! car.fromRamp || lane == 0 then return lane
        val target = lane - 1                                         // one lane inward

        val (mySpeed, innerSpeed, hasRoom) =
            if mesoSegs.contains (seg) then
                val mine  = mesoLink(lane)(seg)
                val inner = mesoLink(target)(seg)
                (mine.entrySpeed (car.vmax), inner.entrySpeed (car.vmax), inner.hasRoom)
            else
                val ahead      = car.leader                           // car ahead in my lane
                val innerAhead = pathway(target).leaderAt (car.corridorPos)   // car ahead in the inner lane
                (if ahead != null then ahead.velocity else car.vmax,
                 if innerAhead != null then innerAhead.velocity else car.vmax,
                 gapsClear (car, target, seg))

        if innerSpeed > mySpeed && hasRoom then target else lane
    end rampLaneMove

    // ----------------------------------------------------------------------------

    /** Move a vehicle on segment `seg` from lane `l1` to the adjacent lane `l2`, at its
     *  current position.  Makes NO decision: the caller (e.g., MOBIL via `driveSegment`)
     *  has already judged the change safe and worthwhile.
     *  @return true if moved; false if the lanes are not adjacent or do not exist
     */
    def changeLane(l1: Int, l2: Int, actor: Vehicle, seg: Int): Boolean =
        if abs(l1 - l2) != 1 then return false

        val fromPath = pathway(l1) // current Pathway  (lane l1)
        val toPath = pathway(l2) // target Pathway   (lane l2)
        if fromPath == null || toPath == null then return false      // a lane does not exist

        //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
        // Where the vehicle lands in the target lane.  Every lane of a Route is
        // built from the same junction list, so the lanes share a segment layout
        // and `corridorPos` carries across unchanged.  The insertion point is the
        // first car ahead of that position in the TARGET lane's list (not a segment
        // `vdeque`, which only holds cars inside `seg.move()`).
        val vAhead = toPath.leaderAt (actor.corridorPos)

        //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
        // --- perform the lane change --------------------------------------------
        fromPath.removeFromAlist(actor) // detach from old lane
        assert(actor.myPathNode == null, s"Vehicle $this not cleared before lane-change insertion!")

        actor.laneID = l2 // update laneID
        actor.pathInfo = toPath.seg(seg).name // update pathInfo
        toPath.addToAlist(actor, vAhead) // insert before vAhead in target lane
        toPath.laneChangeStat.tally (l2 - l1) // count the change where it happens (+1 / -1)
        true
    end changeLane

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Drive one vehicle along segment `seg`: this route's car-following model decides
     *  a lane change (MOBIL, `Dynamics.laneChange`), `changeLane` makes it, then the
     *  vehicle car-follows to the end of the segment.  The one verb drive loops call.
     *  @param car  the vehicle (in one of this route's lanes)
     *  @param seg  the segment index it is about to drive
     */
    def driveSegment (car: Vehicle, seg: Int): Unit =
        val dir = motion.laneChange (car, this)                       // -1, 0, +1 (decides only)
        if dir != 0 then changeLane (car.laneID, car.laneID + dir, car, seg)
        pathway(car.laneID).seg(seg).move ()                          // car-follow on the (new) lane
    end driveSegment

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Drive one vehicle along segment `seg` with the SIMPLE (pre-MOBIL) lane rule:
     *  if its leader is almost stopped (< 0.1 vmax), try one lane over (left, or
     *  right from lane 0), only when the target lane has a safety-distance gap ahead
     *  and behind; then car-follow.  Drop-in alternative to `driveSegment` (MOBIL).
     *  @param car  the vehicle (in one of this route's lanes)
     *  @param seg  the segment index it is about to drive
     */
    def driveSegmentSimple (car: Vehicle, seg: Int): Unit =

        //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
        //  Decide (rule 1, then rule 2), then move (changeLane)
        //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
        val lane   = car.laneID
        var target = lane
        target = laneChangeMove (car, seg)                            // rule 1: SIMPLE lane change, all cars
        if target == lane then target = rampLaneMove (car, seg)       // rule 2: ramp cars spread inward
        if target != lane then changeLane (lane, target, car, seg)    // move only (no decision inside)

        //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
        //  Car-follow on the (possibly new) lane
        //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
        pathway(car.laneID).seg(seg).move ()
    end driveSegmentSimple

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** The pre-MOBIL safety test: true when lane `target` has at least the segment's
     *  `safetydist` of bumper-to-bumper gap ahead of and behind the car's position.
     *  @param car     the vehicle wanting to change
     *  @param target  the lane it wants to move into
     *  @param seg     the segment it is on
     */
    def gapsClear (car: Vehicle, target: Int, seg: Int): Boolean =
        val toPath    = pathway(target)
        val pos       = car.corridorPos                               // same frame in every lane
        val safe      = toPath.seg(seg).safetydist                    // 20 m
        val vAhead    = toPath.leaderAt (pos)                         // first car ahead of pos in the target lane
        val vBehind   = if vAhead != null then vAhead.follower        // the car just behind pos, or
                        else toPath.getFirst                          //   nobody ahead -> the front car is behind pos
        val gapAhead  = if vAhead != null then vAhead.corridorPos - pos - Vehicle.len
                        else Double.PositiveInfinity
        val gapBehind = if vBehind != null then pos - vBehind.corridorPos - Vehicle.len
                        else Double.PositiveInfinity
        gapAhead >= safe && gapBehind >= safe
    end gapsClear

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    //  MERGE LANE AND SPREAD (design docs/phd-papers/2026-12-02_ramp_merge_spread_design.md)
    //  A ramp car joins a merge lane that only ramp cars use, so the join never
    //  conflicts with anyone; it moves into the outer lane at the junctions along
    //  that lane when the MOBIL safety test passes, and waits at the lane end if it
    //  must.  Near a merge, cars in any lane but the innermost move inward when the lane
    //  ahead is denser.  As everywhere in this class, lane changes happen only at
    //  segment starts (junctions); `changeLane` makes every move.
    //  The model supplies the layout once (`setMergeLayout`); no layout = no effect.
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private var auxLane    = -1                                     // the merge lane (-1 = none)
    private var auxSegs    = Set.empty [Int]                        // segments on which the merge lane exists
    private var zoneSegs   = Set.empty [Int]                        // segments that start inside a merge influence area
    private var spreadDk   = 6.0                                    // veh/km: density difference that triggers a spread move
    private var window     = 200.0                                  // m: look-ahead of the density comparison
    private var bSafe      = 4.0                                    // m/s^2: braking that nobody may exceed (MOBIL safety)
    private val coopReach  = 150.0                                  // m: IDM's free range; farther cars are left alone
    private val vFloor     = 1.0                                    // m/s: lowest desired speed (keeps (v/vmax)^4 finite)
    private val coopVmax   = Map [Vehicle, Double] ()               // cars slowed by a merge -> their own desired speed
    private val laneEndQueue = Map [Int, WaitQueue] ()                       // lane-end segment -> its waiting cars
    private val entryQueue   = Map [Int, WaitQueue] ()                       // merge-lane entry segment -> ramp cars held on the ramp

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Give this route a merge lane and merge influence areas.
     *  @param aux        the merge lane (outside the outer lane, so `aux - 1` is the outer lane)
     *  @param auxOn      the segments on which the merge lane exists
     *  @param zones      the segments that start inside a merge influence area
     *  @param dk         density difference (veh/km) that makes a car spread inward
     *  @param lookAhead  metres of lane ahead compared by the spread rule
     *  @param safeBrake  braking (m/s^2) nobody may exceed because of a lane change
     *  @param zip        whether a car at a lane end merges by the zipper (`zipperMerge`)
     *                    instead of waiting for a gap (`waitToMerge`); default off
     */
    def setMergeLayout (aux: Int, auxOn: Set [Int], zones: Set [Int], dk: Double = 6.0,
                        lookAhead: Double = 200.0, safeBrake: Double = 4.0, zip: Boolean = false): Unit =
        require (aux > 0 && aux < pathway.length, s"Route $name: merge lane $aux is not a lane")
        auxLane = aux; auxSegs = auxOn; zoneSegs = zones
        spreadDk = dk; window = lookAhead; bSafe = safeBrake
        zipper = zip
        require (! zip || motion == IDMDynamics, s"Route $name: the zipper needs IDM (Vehicle.yieldTo is read by IDMDynamics only)")
//        if zip && zipLog == null then                                 // TEST: zipper diagnostic, remove after one run
//            zipLog = new EasyWriter ("simulation/i210wga/micro", "zipper_checks.csv")
//            zipLog.println ("kind,t,seg,carT0,pass,gapAhead,gapBehind,needed,vCar,vLdr,vFol,yielder,qSize")
//            zipLog.flush ()
//        end if
        laneEndQueue.clear ()
        entryQueue.clear ()
        zipFor.clear ()
        zipYielder.clear ()
        zipLast.clear ()
        for s <- 1 until segments if isLaneEnd (s) do
            laneEndQueue(s) = new WaitQueue (s"${name}_laneEnd_$s", pathway(aux).seg(s).from.at)
        for s <- 0 until segments if isEntry (s) do
            entryQueue(s) = new WaitQueue (s"${name}_mergeEntry_$s", pathway(aux).seg(s).from.at)
    end setMergeLayout

    /** Whether the merge lane ends at the start of segment `seg`. */
    private def isLaneEnd (seg: Int): Boolean =
        seg > 0 && ! auxSegs.contains (seg) && auxSegs.contains (seg - 1)

    /** Whether a merge lane starts at the start of segment `seg` (a ramp joins it there). */
    private def isEntry (seg: Int): Boolean =
        auxSegs.contains (seg) && ! auxSegs.contains (seg - 1)

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Fraction of its merge lane already behind a car about to drive segment `seg`:
     *  0 at the merge, rising toward 1 near the lane end.
     *  @param seg  a segment on which the merge lane exists
     */
    private def auxProgress (seg: Int): Double =
        var before = 0
        var s      = seg - 1
        while s >= 0 && auxSegs.contains (s) do
            before += 1; s -= 1
        end while
        var after = 0
        s = seg
        while auxSegs.contains (s) do
            after += 1; s += 1
        end while
        if before + after > 0 then before.toDouble / (before + after) else 0.0
    end auxProgress

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Density of lane `lane` over the segments starting at `seg` that cover the
     *  look-ahead: vehicles on them over their total length, micro and meso alike
     *  (`TrafficLink`).  A fixed window, so one car on a 50 m segment does not read
     *  as 20 veh/km.  Derived, stores nothing.
     *  @param lane       the lane
     *  @param seg        the first segment of the window
     *  @param lookAhead  metres to cover (whole segments are counted)
     *  @return density in veh/km
     */
    def densityAhead (lane: Int, seg: Int, lookAhead: Double = window): Double =
        var n   = 0
        var len = 0.0
        var s   = seg
        while s < segments && len < lookAhead do
            val lk = link (lane, s)
            n   += lk.vehicleCount
            len += lk.length
            s   += 1
        end while
        if len > 0.0 then n / (len / 1000.0) else 0.0
    end densityAhead

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** MOBIL safety test for a car moving into lane `target` at its current position
     *  (micro): neither the car behind its new leader nor its new follower behind it
     *  would brake harder than `brake`.  An overlap fails (acceleration -infinity).
     *  @param car     the vehicle wanting to change
     *  @param target  the lane it wants to enter
     *  @param brake   the braking limit (m/s^2)
     */
    def safeToEnter (car: Vehicle, target: Int, brake: Double = bSafe): Boolean =
        val toPath = pathway(target)
        val pos    = car.corridorPos                                  // same frame in every lane
        val ldr    = toPath.leaderAt (pos)                            // its new leader
        val fol    = if ldr != null then ldr.follower                 // its new follower, or
                     else toPath.getFirst                             //   nobody ahead -> the front car is behind pos
        motion.accelFor (car, ldr) >= -brake && motion.accelFor (fol, car) >= -brake
    end safeToEnter

    /** Room test for a move into `target` on segment `seg`: the MOBIL safety test on a
     *  micro segment; on a meso segment the same test on the link's average gap (a link
     *  has no positions): link room, and an average gap no smaller than `safeGap`.
     */
    private def canEnter (car: Vehicle, target: Int, seg: Int, brake: Double): Boolean =
        if mesoSegs.contains (seg) then
            val lk     = mesoLink(target)(seg)
            val avgGap = lk.length / (lk.vehicleCount + 1) - Vehicle.len     // with the car added
            lk.hasRoom && avgGap >= safeGap (lk.entrySpeed (car.vmax), car.vmax, brake)
        else safeToEnter (car, target, brake)
    end canEnter

    /** The smallest gap at which an IDM follower at speed `v`, behind a leader at the
     *  same speed, brakes no harder than `brake` (MOBIL's safety limit):
     *  amax (1 - (v/vmax)^del - (sStar / g)^2) = -brake, sStar = s0 + v T, solved for g.
     *  @param v      the speed of both cars (the link speed)
     *  @param vmax   the follower's desired speed
     *  @param brake  the braking limit (m/s^2)
     */
    private def safeGap (v: Double, vmax: Double, brake: Double): Double =
        val sStar = Vehicle.s + v * Vehicle.T
        sStar / math.sqrt (1.0 + brake / Vehicle.amax - math.pow (v / vmax, Vehicle.del))
    end safeGap

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Merge-lane and spread rule for a car about to drive segment `seg` (micro and
     *  meso).  Decides only; the caller makes the move.
     *    merge lane:  move into the outer lane when it is safe (meso: has room); the
     *                 braking accepted grows from bSafe to 2 bSafe toward the lane end;
     *                 at the lane end on a meso segment, move (the link admission waits)
     *    spread:      in a merge influence area, a car in any lane but the innermost
     *                 moves one lane inward when the lane ahead is denser than the inner
     *                 lane by `spreadDk`; upstream of a merge, cars still in the merge
     *                 lane count as outer-lane demand (courtesy)
     *  @param car  the vehicle about to drive segment `seg`
     *  @param seg  the segment index
     *  @return the lane to drive `seg` on
     */
    def mergeLaneMove (car: Vehicle, seg: Int): Int =
        val lane = car.laneID
        if auxLane < 0 || seg == 0 then return lane
        if lane == auxLane then
            if isLaneEnd (seg) then return auxLane - 1
            val brake = bSafe * (1.0 + auxProgress (seg))
            return if canEnter (car, auxLane - 1, seg, brake) then auxLane - 1 else lane
        end if
        if lane > 0 && zoneSegs.contains (seg) then
            var kOwn = densityAhead (lane, seg)
            if lane == auxLane - 1 && ! auxSegs.contains (seg) then kOwn += densityAhead (auxLane, seg)   // courtesy
            if kOwn - densityAhead (lane - 1, seg) >= spreadDk && canEnter (car, lane - 1, seg, bSafe) then
                return lane - 1
        end if
        lane
    end mergeLaneMove

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Drive one vehicle along micro segment `seg` with the merge-lane layout: a car
     *  at the end of the merge lane waits until it can enter the outer lane; any
     *  other car applies rule 1 (never into the merge lane), then `mergeLaneMove`;
     *  then it car-follows.  An outer-lane car crossing the junction after a lane end
     *  wakes the car waiting there.
     *  @param car  the vehicle (in one of this route's lanes)
     *  @param seg  the segment index it is about to drive
     */
    def driveSegmentMerge (car: Vehicle, seg: Int): Unit =
        restoreSpeed (car)                                               // cooperation lasts one segment
        val lane = car.laneID
        if lane == auxLane && isLaneEnd (seg) then
            if zipper then zipperMerge (car, seg) else waitToMerge (car, seg)
        else
            var target = if lane == auxLane then lane else laneChangeMove (car, seg)   // rule 1
            if target == lane then target = mergeLaneMove (car, seg)
            if target != lane then changeLane (lane, target, car, seg)
            else if lane == auxLane then mergeCooperate (car, seg)       // no gap yet: line up, the car behind yields
        end if
        if lane == auxLane then                                          // room may have opened at a merge-lane entry
            if isEntry (seg - 1) then wakeEntry (seg - 1)                //   it left the first merge-lane segment
            if car.laneID != auxLane && isEntry (seg) then wakeEntry (seg)   // it left the merge lane at the entry
        end if
        passLaneEnd (car, seg)
        zipPass (car)                                                    // a zipper yielder crossing a junction
        pathway(car.laneID).seg(seg).move ()
    end driveSegmentMerge

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Cooperative merge, for one segment, when a merge-lane car could not enter the
     *  outer lane at the start of segment `seg` in the second half of its merge lane:
     *      it lines up:   its desired speed becomes the speed of the outer-lane car
     *                     ahead of it, so it drops in behind that car
     *      behind yields: the outer-lane car just behind it takes the merging car's
     *                     speed as its desired speed, so a gap opens
     *  Both slow through IDM's own free-road term, never harder than bmax.  Leaders
     *  and lane lists are untouched; `restoreSpeed` at each car's next junction undoes it.
     *  @param car  the merge-lane vehicle that found no gap
     *  @param seg  the segment it is about to drive
     */
    private def mergeCooperate (car: Vehicle, seg: Int): Unit =
        if auxProgress (seg) < 0.5 then return                          // early in the lane: it still has room to find a gap
        val outer = pathway(auxLane - 1)
        val pos   = car.corridorPos                                     // same frame in every lane
        val ldr   = outer.leaderAt (pos)                                // outer-lane car ahead of it
        val fol   = if ldr != null then ldr.follower                    // outer-lane car behind it, or
                    else outer.getFirst                                 //   nobody ahead -> the front car is behind
        if ldr != null && ldr.corridorPos - pos <= coopReach then
            coopVmax.getOrElseUpdate (car, car.vmax)                    // remember its own desired speed once
            car.vmax = max (ldr.velocity, vFloor)                       // line up behind it
        if fol != null && pos - fol.corridorPos <= coopReach then
            coopVmax.getOrElseUpdate (fol, fol.vmax)
            fol.vmax = min (fol.vmax, max (car.velocity, vFloor))       // yield: ease off to the merging car's speed
    end mergeCooperate

    /** End any cooperation: back to the car's own desired speed (VSource sets it from PeMS). */
    private def restoreSpeed (car: Vehicle): Unit =
        coopVmax.remove (car).foreach (v => car.vmax = v)

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Whether the start of the merge lane at segment `seg` has room for one more car:
     *  the nearest merge-lane car at or ahead of the entry is at least a car length
     *  plus the minimum gap s0 away.  Derived from the lane list, stores nothing.
     *  @param seg  the merge-lane entry segment
     */
    def mergeLaneRoom (seg: Int): Boolean =
        val aux   = pathway(auxLane)
        val entry = aux.cumLen(seg)                                      // entry point, in the corridorPos frame
        val ahead = aux.leaderAt (entry - 1e-6)                          // a car standing at the entry counts
        ahead == null || ahead.corridorPos - entry - Vehicle.len >= Vehicle.s
    end mergeLaneRoom

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Hold a ramp car at the end of its ramp until the merge lane has room at its
     *  entry, so the cars behind it line up on the ramp instead of stacking at the
     *  merge.  It waits in that entry's queue; a merge-lane car leaving the first
     *  segment, or leaving the lane at the entry, wakes it (no polling).  Its speed
     *  is not touched here: it gets `insertionSpeed` when it joins the merge lane.
     *  The caller keeps the car in the ramp's list until this returns.
     *  @param car  the ramp car at the merge junction
     *  @param seg  the merge-lane entry segment
     */
    def awaitMergeLaneRoom (car: Vehicle, seg: Int): Unit =
        val q      = entryQueue(seg)
        val dir    = pathway(auxLane).director                          // Route itself is not a model part
        var waited = false
//        logEntry (car, seg, q)                                           // TEST
        while ! mergeLaneRoom (seg) do
            waited = true
            q.director = dir
            q.waitIn ()                                                  // woken by `wakeEntry`
//            logEntry (car, seg, q)                                       // TEST
        end while
        if ! waited then q.noWait ()                                     // waiting-time statistic over every ramp car
    end awaitMergeLaneRoom

    /** Wake the first ramp car held at the merge-lane entry that starts segment `seg`. */
    private def wakeEntry (seg: Int): Unit =
        entryQueue.get (seg) match
            case Some (q) if q.nonEmpty => q.dequeue ().schedule (0.0)
            case _                      =>
    end wakeEntry

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Speed a merge-lane car takes when it enters the merge lane or the outer lane:
     *  the speed of the nearest outer-lane car beside it (Leclercq et al. 2011, 2.2:
     *  inserting cars adopt the main road speed), but not faster than a slower
     *  merge-lane car just ahead of it.  No outer-lane car within `coopReach` -> its
     *  own desired speed.  Derived, stores nothing.
     *  @param car  the vehicle in the merge lane
     *  @param seg  the segment it is about to drive (or the first one past the lane end)
     */
    def insertionSpeed (car: Vehicle, seg: Int): Double =
        val outer = pathway(auxLane - 1)
        val pos   = car.corridorPos                                     // same frame in every lane
        val ldr   = outer.leaderAt (pos)                                // outer-lane car ahead of it
        val fol   = if ldr != null then ldr.follower                    // outer-lane car behind it, or
                    else outer.getFirst                                 //   nobody ahead -> the front car is behind
        val dLdr  = if ldr != null then ldr.corridorPos - pos else Double.PositiveInfinity
        val dFol  = if fol != null then pos - fol.corridorPos else Double.PositiveInfinity
        val near  = if dLdr <= dFol then ldr else fol                   // the nearer one
        var v     = if min (dLdr, dFol) <= coopReach then near.velocity else car.vmax
        val ahead = car.leader                                          // merge-lane car ahead of it
        if ahead != null && ahead.corridorPos - pos <= coopReach then v = min (v, ahead.velocity)
        v
    end insertionSpeed

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** A car about to drive segment `seg` has crossed its start junction: if it is in
     *  the outer lane and a merge lane ended one junction back, wake the car waiting
     *  there.  `driveSegmentMerge` calls this; a meso drive loop calls it as well,
     *  because the segment after a lane end may be meso in a mixed model.
     *  @param car  the vehicle (its lane already chosen for `seg`)
     *  @param seg  the segment index it is about to drive
     */
    def passLaneEnd (car: Vehicle, seg: Int): Unit =
        if auxLane > 0 && car.laneID == auxLane - 1 then wakeLaneEnd (seg - 1)
    end passLaneEnd

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** A car at the end of the merge lane (start of `seg`) takes the outer lane's
     *  speed (`insertionSpeed`) and slots into the nearest gap that `forcedGapOK`
     *  accepts (Leclercq et al. 2011: every insertion happens within the merge lane,
     *  at the main road speed).  Only when there is no such gap, i.e. the outer lane
     *  is packed, does it wait in that lane end's queue; an outer-lane car passing
     *  the next junction wakes it (no polling).  Its speed is never reset to 0.
     *  @param car  the vehicle at the lane end
     *  @param seg  the first segment past the lane end
     */
    private def waitToMerge (car: Vehicle, seg: Int): Unit =
        val q      = laneEndQueue(seg)
        val target = auxLane - 1
        val dir    = pathway(auxLane).director                     // Route itself is not a model part
        var waited = false
        car.velocity = insertionSpeed (car, seg)                   // enter at the outer lane's speed
        while ! forcedGapOK (car, target) do
            waited = true
            q.director = dir
            q.waitIn ()                                            // woken by `wakeLaneEnd`
            car.velocity = insertionSpeed (car, seg)
        end while
        if ! waited then q.noWait ()                               // waiting-time statistic over every arrival
        changeLane (auxLane, target, car, seg)
    end waitToMerge

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Forced-merge test for a car entering lane `target` at its current position:
     *  no contact is possible under the engine's own limits.  After the move the new
     *  follower brakes at most |bmax| while the car pulls away at up to amax, so the
     *  gap behind shrinks by at most closing^2 / (2 (|bmax| + amax)) and must still
     *  leave s0; the gap ahead must be at least s0.  Derived, stores nothing.
     *  @param car     the vehicle forcing its way in
     *  @param target  the lane it enters
     */
    private def forcedGapOK (car: Vehicle, target: Int): Boolean =
        val toPath    = pathway(target)
        val pos       = car.corridorPos                            // same frame in every lane
        val ldr       = toPath.leaderAt (pos)                      // its new leader
        val fol       = if ldr != null then ldr.follower           // its new follower, or
                        else toPath.getFirst                       //   nobody ahead -> the front car is behind pos
        gapOK (car, ldr, fol)
    end forcedGapOK

    /** The test of `forcedGapOK` for given neighbours: `ldr` ahead of the car and `fol`
     *  behind it in the lane it enters (either may be null).  Derived, stores nothing.
     *  @param car  the vehicle forcing its way in
     *  @param ldr  its new leader
     *  @param fol  its new follower
     */
    private def gapOK (car: Vehicle, ldr: Vehicle, fol: Vehicle): Boolean =
        val pos       = car.corridorPos                            // same frame in every lane
        val gapAhead  = if ldr != null then ldr.corridorPos - pos - Vehicle.len
                        else Double.PositiveInfinity
        val gapBehind = if fol != null then pos - fol.corridorPos - Vehicle.len
                        else Double.PositiveInfinity
        val closing   = if fol != null then max (0.0, fol.velocity - car.velocity) else 0.0
        val needed    = Vehicle.s + closing * closing / (2.0 * (abs (Vehicle.bmax) + Vehicle.amax))
        gapAhead >= Vehicle.s && gapBehind >= needed
    end gapOK

    /** Wake the first car waiting at the lane end that starts segment `endSeg`. */
    private def wakeLaneEnd (endSeg: Int): Unit =
        laneEndQueue.get (endSeg) match
            case Some (q) if q.nonEmpty => q.dequeue ().schedule (0.0)
            case _                      =>
    end wakeLaneEnd

    /** A copy of the lane-end waiting queues (segment -> queue), for reporting waiting times. */
    def laneEndQueues: Map [Int, WaitQueue] = laneEndQueue.clone ()

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    //  ZIPPER MERGE (option of `driveSegmentMerge`, on with `setMergeLayout (zip = true)`)
    //  At the end of a merge lane the merge is mandatory and cooperative: the
    //  outer-lane car just behind the waiting car is asked to yield; the waiting car
    //  enters when `forcedGapOK` passes.
    //  Turns alternate: the car that yielded last is not asked by the next merging car,
    //  so the two streams take turns (1:1) when the outer lane is full.
    //  Events only (no polling): the waiting car is woken by an outer-lane car crossing
    //  the junction past the lane end (`passLaneEnd`) and by its yielder crossing a junction.
    //  With the option off the maps stay empty and `driveSegmentMerge` is unchanged.
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private var zipper       = false                                // zipper at lane ends (setMergeLayout)
    private val zipFor       = Map [Vehicle, Int] ()                // yielding car -> the lane end it yields at
    private val zipYielder   = Map [Int, Vehicle] ()                // lane end -> the car yielding there now
    private val zipLast      = Map [Int, Vehicle] ()                // lane end -> the car that yielded last (turn-taking)

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Zipper at a lane end: the car takes the outer lane's speed, asks the outer-lane
     *  car behind it to yield, and waits in the lane end's queue until `forcedGapOK`
     *  passes; then it enters the outer lane and its yielder is released.
     *  @param car  the vehicle at the lane end
     *  @param seg  the first segment past the lane end
     */
    private def zipperMerge (car: Vehicle, seg: Int): Unit =
        val q      = laneEndQueue(seg)
        val target = auxLane - 1
        val dir    = pathway(auxLane).director                          // Route itself is not a model part
        var waited = false
        car.velocity = insertionSpeed (car, seg)                        // enter at the outer lane's speed
//        logLaneEnd (car, seg, q)                                         // TEST
        while ! forcedGapOK (car, target) do
            askYield (car, seg)
            waited = true
            q.director = dir
            q.waitIn ()                                                  // woken by `wakeLaneEnd`
            car.velocity = insertionSpeed (car, seg)
//            logLaneEnd (car, seg, q)                                     // TEST
        end while
        if ! waited then q.noWait ()                                     // waiting-time statistic over every arrival
        changeLane (auxLane, target, car, seg)
        releaseYielder (seg)                                             // it now follows the merged car
    end zipperMerge

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Ask the outer-lane car just behind `car` (within `coopReach`) to yield at lane
     *  end `endSeg`: not the car that yielded last there (turns alternate), not a car
     *  already yielding.  If a different car is behind now, the old yielder is released.
     *  @param car     the vehicle waiting at the lane end
     *  @param endSeg  the first segment past the lane end
     */
    private def askYield (car: Vehicle, endSeg: Int): Unit =
        val outer   = pathway(auxLane - 1)
        val pos     = car.corridorPos                                   // same frame in every lane
        val ldr     = outer.leaderAt (pos)                              // outer-lane car ahead of it
        val fol     = if ldr != null then ldr.follower                  // outer-lane car behind it, or
                      else outer.getFirst                               //   nobody ahead -> the front car is behind
        val current = zipYielder.get (endSeg)
        val same    = current.exists (_ eq fol)                         // already yielding to it
        if current.nonEmpty && ! same then releaseYielder (endSeg)      // someone else is behind now

        val inReach = fol != null && pos - fol.corridorPos <= coopReach
        val hadTurn = zipLast.get (endSeg).exists (_ eq fol)            // it yielded last: the turn passes on
        val busy    = fol != null && zipFor.contains (fol)              // yielding at another lane end
        val stopDist = if fol != null then fol.velocity * fol.velocity / (2.0 * abs (Vehicle.bmax)) else 0.0   // hard limit: bmax = -2 in this run
        val canStop  = fol != null && pos - fol.corridorPos - Vehicle.len - Vehicle.s >= stopDist
        if ! same && inReach && canStop && ! hadTurn && ! busy then
            fol.yieldTo        = car
            zipFor(fol)        = endSeg
            zipYielder(endSeg) = fol
        end if
        for y <- zipYielder.get (endSeg) do armWake (y, car, endSeg)    // new or same yielder: (re)arm
    end askYield

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Arm a one-shot check on yielder `y`, run by IDM on each of its ticks: when the
     *  waiting car could enter now, disarm and wake it.
     *  @param y       the yielder (right behind the waiting car; its leader is the car's new leader)
     *  @param car     the vehicle waiting at the lane end
     *  @param endSeg  the first segment past the lane end
     */
    private def armWake (y: Vehicle, car: Vehicle, endSeg: Int): Unit =
        y.yieldWake = () =>
            if gapOK (car, y.leader, y) then
                y.yieldWake = null
                wakeLaneEnd (endSeg)
    end armWake

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Release the car yielding at lane end `endSeg` (if any); it becomes the last
     *  yielder there.
     *  @param endSeg  the first segment past the lane end
     */
    private def releaseYielder (endSeg: Int): Unit =
        for y <- zipYielder.remove (endSeg) do
            zipFor.remove (y)
            y.yieldTo       = null
            y.yieldWake     = null
            zipLast(endSeg) = y
        end for
    end releaseYielder

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** A yielding car crossing a junction: if it has left the outer lane or passed the
     *  lane end, release it; either way wake the car waiting there to look again.
     *  @param car  the vehicle crossing a junction (any car; only a yielder counts)
     */
    private def zipPass (car: Vehicle): Unit =
        for endSeg <- zipFor.get (car) do
            val endPos = pathway(auxLane).cumLen(endSeg)                // the lane end, in the corridorPos frame
            val passed = car.laneID != auxLane - 1 || car.corridorPos >= endPos
            if passed then releaseYielder (endSeg)
            wakeLaneEnd (endSeg)
        end for
    end zipPass

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // TEST: zipper diagnostic, remove after one run.  One CSV row per merge check
    // (log/simulation/i210wga/micro/zipper_checks.csv), only when the zipper is on.
    // A car is keyed by its arrival time (carT0); an empty field means no such car.
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

//    private var zipLog: EasyWriter = null                           // TEST
//
//    /** TEST: a number for the CSV, or an empty field when it is infinite or NaN. */
//    private def csvNum (x: Double): String =
//        if x.isFinite then f"$x%.2f" else ""
//
//    /** TEST: log one lane-end check, with the same gap terms `forcedGapOK` compares.
//     *  `yielder` = 1 when a yielder is assigned at the time of the check.
//     */
//    private def logLaneEnd (car: Vehicle, seg: Int, q: WaitQueue): Unit =
//        if zipLog != null then
//            val toPath    = pathway(auxLane - 1)
//            val pos       = car.corridorPos
//            val ldr       = toPath.leaderAt (pos)
//            val fol       = if ldr != null then ldr.follower else toPath.getFirst
//            val gapAhead  = if ldr != null then ldr.corridorPos - pos - Vehicle.len else Double.PositiveInfinity
//            val gapBehind = if fol != null then pos - fol.corridorPos - Vehicle.len else Double.PositiveInfinity
//            val closing   = if fol != null then max (0.0, fol.velocity - car.velocity) else 0.0
//            val needed    = Vehicle.s + closing * closing / (2.0 * (abs (Vehicle.bmax) + Vehicle.amax))
//            val pass      = if gapAhead >= Vehicle.s && gapBehind >= needed then 1 else 0
//            val vLdr      = if ldr != null then ldr.velocity else Double.NaN
//            val vFol      = if fol != null then fol.velocity else Double.NaN
//            val yielder   = if zipYielder.contains (seg) then 1 else 0
//            val clock     = pathway(auxLane).director.clock
//            zipLog.println (s"laneEnd,${csvNum (clock)},$seg,${csvNum (car.arrivalT)},$pass," +
//                            s"${csvNum (gapAhead)},${csvNum (gapBehind)},${csvNum (needed)}," +
//                            s"${csvNum (car.velocity)},${csvNum (vLdr)},${csvNum (vFol)},$yielder,${q.size}")
//            zipLog.flush ()
//        end if
//    end logLaneEnd
//
//    /** TEST: log one merge-lane entry check (`mergeLaneRoom`): gapAhead is the room
//     *  from the entry to the nearest merge-lane car at or ahead of it.
//     */
//    private def logEntry (car: Vehicle, seg: Int, q: WaitQueue): Unit =
//        if zipLog != null then
//            val aux      = pathway(auxLane)
//            val entry    = aux.cumLen(seg)
//            val ahead    = aux.leaderAt (entry - 1e-6)
//            val gapAhead = if ahead != null then ahead.corridorPos - entry - Vehicle.len else Double.PositiveInfinity
//            val pass     = if mergeLaneRoom (seg) then 1 else 0
//            val vLdr     = if ahead != null then ahead.velocity else Double.NaN
//            val clock    = aux.director.clock
//            zipLog.println (s"entry,${csvNum (clock)},$seg,${csvNum (car.arrivalT)},$pass," +
//                            s"${csvNum (gapAhead)},,${csvNum (Vehicle.s)}," +
//                            s"${csvNum (car.velocity)},${csvNum (vLdr)},,,${q.size}")
//            zipLog.flush ()
//        end if
//    end logEntry

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    /**
     * A forcemerge that allows a vehicle to make mandatory lane changes,
     * as in the case of highway offramps where the vehicles that did not exit
     * must merge back into the mainline traffic.
     */
    def forceMerge(l1:Int, availLanes: Range, car: Vehicle, seg:Int): Int =

        val fromPath = pathway(l1) // current Pathway  (lane l1)
        var bestLane = -1     // initialize best lane to -1 (no best lane found for now)
        var minGap = -1.0      //fromPath.seg(seg).safetydist  // initialize minGap to a large value

        val pos = car.corridorPos    // where the car lands in whichever lane it picks

        // look for the best lane to merge into using max space availability as the criteria
        cfor(availLanes){ i =>
            if pathway(i) != null then
                // Leader from lane i's list, searched from the car's own position.
                // A segment vdeque cannot answer this: it holds only the cars
                // currently inside seg.move(), so it misses a leader one segment
                // downstream and reports the lane as wide open.
                val vAhead = pathway(i).leaderAt (pos)

                // compute the gap ahead:
                // if there is no vehicle ahead, then the gap is infinite
                val gapAhead = if vAhead == null then Double.PositiveInfinity
                else vAhead.corridorPos - pos - Vehicle.len

                if gapAhead > minGap then
                    minGap = gapAhead
                    bestLane = i
                end if
            end if
        }

        if bestLane == -1 then bestLane = availLanes.start  // no available lane found, stay in the same lane

        // we can try standard adjacent lane change first
        val adjacent = abs(bestLane - l1) == 1    // adjacent lane
        val changed = adjacent && changeLane(l1, bestLane, car, seg)   // try standard lane change
        if changed then return bestLane    // successful standard lane change

        // force insert even if safety fails (lane ends).  The safety check is
        // what is being skipped here -- the ordering is not: the car still has
        // to land in the right place in the target lane's list.
        val toPath = pathway(bestLane)
        val vAhead = toPath.leaderAt (pos)

        fromPath.removeFromAlist(car)
        car.laneID = bestLane
        car.pathInfo = toPath.seg(seg).name
        toPath.addToAlist(car, vAhead)

        bestLane
    end forceMerge


    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Get the first vehicle in the specified lane.
     *  @param i  the index of the pathway/lane
     */
    def getFirst(i: Int): Vehicle = if pathway(i) != null then pathway(i).getFirst else null

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Get the last vehicle in the specified lane.
     *  @param i  the index of the lane
     */
    def getLast(i: Int): Vehicle = if pathway(i) != null then pathway(i).getLast else null

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Get the Pathway at index i.
     *  @param i  the lane index
     */
    def path(i: Int): Pathway = pathway(i)

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    /** Return the shared junctions.
     */
    def junctions: Array[Junction] = junc


    /** Return the number of segments (same for all Pathways).
     */
    def segments: Int = pathway(0).seg.length


     // reurn the pathway of this lane


    // 90-degree unit vector to the road centre-line
    /** Calculate the amount of shift in the x and y directions.
     */
    private def calcShift2: VectorD =
        val dx = to.at(0) - from.at(0)
        val dy = to.at(1) - from.at(1)
        val hyp = math.hypot(dx, dy)
        VectorD(dy / hyp, -dx / hyp)
    end calcShift2

    /** Calculate the amount of shift in the x and y directions.
     */
    private def calcShift: VectorD =
        val xdist = from.at(0) - to.at(0)
        val ydist = from.at(1) - to.at(1)
        val hyp = math.hypot(xdist, ydist)
        VectorD((ydist / hyp) * GAP, -(xdist / hyp) * GAP)
    end calcShift

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    /** Display the Route by displaying each Pathway.
     */
    override def display(): Unit =
        for l <- pathway if l != null do l.display()
        for lane <- mesoLink; link <- lane if link != null do link.display()
    end display

end Route
