
//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Wed Dec 30 2026
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    I210WGA_withMeso: I-210 W Glendora-Azusa, mixed resolution.  Cloned from
 *           `I210W_withMeso` (Pasadena) with the `I210WGA` differences.  The segments
 *           just before each diverge and just after each merge stay micro; the rest
 *           run as meso links with the IDM-derived diagram.
 */

package scalation
package simulation
package process
package model
package i210wga

import scala.math.min

import scalation.dynamics.IdmFlux
import scalation.mathstat.{MatrixD, VectorD}
import scalation.random.{Sharp, Uniform}
import scalation.{cfor, debugf}
import scalation.simulation.process.config.{CarFollowingModel, DynamicsConfig, PeMSDataHelper, PeMSDemand}
import scalation.simulation.process.*
import scalation.simulation.process.model.calroute101.{CalRouteReadings, SimulationReport, TrafficModelBuilder}

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Run the I210WGA mixed model once on the default day, animated.
 *  > runMain scalation.simulation.process.model.i210wga.runI210WGA_withMeso
 */
@main def runI210WGA_withMeso (): Unit =
    val model = new I210WGA_withMeso ()
    model.simulate ()
    model.waitFinished ()
    Model.shutdown ()
end runI210WGA_withMeso

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** The `I210WGA_withMeso` class simulates the Glendora-Azusa stretch with micro
 *  segments at the ramps and meso links elsewhere.  As `I210W_withMeso`, with the
 *  `I210WGA` differences:
 *    - an Azusa NB car joins the added lane L5 and only car-follows to the sink:
 *      it is never held for merge-lane room and never merges
 *    - the zipper runs at each merge-lane end (all lane ends are micro)
 *    - sensor10 counts 5 lanes; the PeMS report covers sensor1-9 (I210WGAEval adds sensor10)
 *
 *  Base segments (`I210WGAConfig.baseSegOf`): 0 warm_up-S1, 1 S1-S2, 2 S2-S3, 3 S3-S4,
 *  4 S4-Grand off, 5 Grand off-Grand NB on, 6 Grand NB on-S5, 7 S5-Grand SB on,
 *  8 Grand SB on-S6, 9 S6-Citrus off, 10 Citrus off-S7, 11 S7-Citrus on, 12 Citrus on-S8,
 *  13 S8-S9, 14 S9-Azusa off, 15 Azusa off-Azusa NB on, 16 Azusa NB on-S10.
 *  Micro: 4, 6, 8, 9, 12, 14, 16 (before a diverge or after a merge, as I210W_withMeso).
 *  Meso:  0, 1, 2, 3, 5, 7, 10, 11, 13, 15.  Every lane of a segment has the same resolution.
 *  @param name       the name of the model
 *  @param reps       the number of replications
 *  @param animating  whether to animate
 *  @param aniRatio   animation speed ratio
 *  @param day        the PeMS data folder (one of `I210WGAConfig.DAYS`)
 */
class I210WGA_withMeso (name: String = "I210WGA_withMeso", reps: Int = 1,
                        animating: Boolean = true, aniRatio: Double = 500.0,
                        val day: String = I210WGAConfig.DEFAULT_DAY)
      extends Model (name, reps, animating, aniRatio)
         with RowTimeLoader
         with CalRouteReadings:

    private val debug = debugf ("I210WGA_withMeso", false)

    /** Base segments that run as meso links (see the class doc); the rest stay micro. */
    private val BASE_MESO = Set (0, 1, 2, 3, 5, 7, 10, 11, 13, 15)
    val MESO_SEGS: Set [Int] = I210WGAConfig.baseSegOf.indices.filter (s => BASE_MESO.contains (I210WGAConfig.baseSegOf(s))).toSet
    require (I210WGAConfig.auxSegs.forall (s => ! MESO_SEGS.contains (s) && ! MESO_SEGS.contains (s + 1)),
             "merge lanes, their lane ends and the added lane must be micro segments")

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Configuration (as I210WGA)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val builder = new TrafficModelBuilder (I210WGAConfig.network,
                                                   I210WGAConfig.demand (day),
                                                   DynamicsConfig.idmDefault)
    builder.summary ()

    private val network  = builder.getNetwork
    private val demand   = builder.getDemand
    private val dynamics = builder.getDynamics

    private val numLanes    = builder.numLanes                 // 4 PeMS lanes
    private val numSegments = builder.numSegments
    private val rampJoinSeg = builder.rampJoinSegments         // on-ramp merge junctions, On order
    private val pemsToJunc  = builder.pemsSensorIndices        // junctions with PeMS sensors (10)
    private val offJuncs    = network.ramps.filter (_.mode == config.RampMode.Off).map (_.joinSegment).toArray

    private val nt = I210WGAConfig.N_BINS
    override val rowTimeSlice: Double = demand.window.binSeconds   // 900 s; VSource, Recorder and setTime follow it

    private val mainlineArrivalSources = builder.mainlineArrivalSources
    private val rampArrivalSources     = builder.rampArrivalSources

    private val exitFractions = I210WGAConfig.exitFractions (demand)
    private val outer = numLanes - 1                               // L4, the exit lane

    private val auxLane = I210WGAConfig.AUX_LANE                  // pathway 4: merge lanes, then the added lane L5

    private val motion = dynamics.carFollowing match
        case CarFollowingModel.IDM    => IDMDynamics
        case CarFollowingModel.Gipps  => GippsDynamics
        case CarFollowingModel.Krause => KraussDynamics

    motion match
        case IDMDynamics    => IDMDynamics.integratorType = IntegratorType.Ballistic
        case GippsDynamics  => GippsDynamics.integratorType = IntegratorType.Ballistic
        case KraussDynamics => KraussDynamics.integratorType = IntegratorType.Ballistic
        case _              =>

    if animating && dgAni != null then
        dgAni.setHudModelName (dynamics.carFollowing.toString + " mixed")
        dgAni.setEdgeLabels (false)                       // many segments x 5 lanes: no segment names

    private val rand        = Uniform (0.0, 1.0)
    private val iArrivalRV  = mainlineArrivalSources(0).getDistribution

    setTime (nt * rowTime)

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Junctions (as I210WGA)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val (w, h) = I210WGAConfig.CANVAS
    private val aniCoords_Main = I210WGAConfig.getMainlineCoordinates ((w, h))
    private val aniCoords_Ramp = I210WGAConfig.getRampCoordinates ((w, h))
    private val (centerPos, offsets) = I210WGAConfig.getVSourceCenterAndOffsets ((w, h))

    private val juncNames = I210WGAConfig.juncNames          // counting sensors, ramps and lane-change junctions
    require (juncNames.length == aniCoords_Main.length, "junction names and coordinates differ in length")

    // sensor10 records 5 lanes (lane 5 = the added lane); every other junction 4.
    private val junc = Array.tabulate (juncNames.length) { i =>
        val nl = if juncNames(i) == I210WGAConfig.LANE5_SENSOR then I210WGAConfig.ROUTE_LANES else numLanes
        if juncNames(i).startsWith ("onR_merge") then
            new Junction (juncNames(i), xy = aniCoords_Main(i), nt = nt, nl = nl)
        else
            new Junction (juncNames(i), Sharp (0.0), aniCoords_Main(i), nt, nl)
    }

    // Drawing only (as I210WGA): junctions no car jumps are not drawn; no crossing
    // moves a token to the centre line.
    private val hiddenPrefix = Seq ("lc_", "laneEnd", "offR_diverge")
    for j <- junc do
        val noJump = hiddenPrefix.exists (p => j.name.startsWith (p))
        if noJump then j.visible = false
        j.drawJump = false
    end for

    private val ramp_sensors = Array.tabulate (aniCoords_Ramp.length) { i =>
        new Junction (s"ramp${i + 1}", xy = aniCoords_Ramp(i), nt = nt, nl = numLanes) }
    private val offRamp_sensors = Array.tabulate (offJuncs.length) { r =>
        new Junction (s"offR_sensor${r + 1}", Sharp (0.0), I210WGAConfig.getOffRampStart ((w, h), r), nt, numLanes) }

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Route with meso segments, real lengths, sinks, sources, ramps
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    // The meso links use the IDM diagram of the micro vehicles' own constants (one calibration).
    private val flowDiagram = new IdmFlux (v0 = Vehicle.vmax, tau = Vehicle.T,
                                           s0 = Vehicle.s, len = Vehicle.len, delta = Vehicle.del)

    private val intermediateJunc = junc.slice (1, junc.length - 1)
    private val route = Route ("Rte", I210WGAConfig.ROUTE_LANES, intermediateJunc, junc(0), junc.last, motion,
                               drawnSlot = I210WGAConfig.DRAWN_SLOT,        // pathway 4 drawn as a full lane outside L4
                               mesoSegs = MESO_SEGS, flowDiagram = Some (flowDiagram))

    // Physics runs on the real GPS lengths, micro lanes and meso links alike.
    for l <- 0 until I210WGAConfig.ROUTE_LANES; s <- 0 until numSegments do
        route.pathway(l).seg(s).length = I210WGAConfig.segmentLengthsM(s)
        if route.mesoLink(l)(s) != null then route.mesoLink(l)(s).length = I210WGAConfig.segmentLengthsM(s)

    // Merge lanes and merge influence areas (Route's merge-lane rule), zipper at each lane
    // end (micro); the added lane is in auxSegs too (so it has no lane end), but its cars
    // never call the merge rule.
    route.setMergeLayout (auxLane, I210WGAConfig.auxSegs, I210WGAConfig.zoneSegs, I210WGAConfig.SPREAD_DK,
                          I210WGAConfig.SPREAD_WINDOW, I210WGAConfig.B_SAFE, zip = true)

    // Draw pathway 4 only where it exists (drawing only)
    for s <- 0 until numSegments if ! I210WGAConfig.auxSegs.contains (s) do
        route.pathway(auxLane).seg(s).visible = false
        if route.mesoLink(auxLane)(s) != null then route.mesoLink(auxLane)(s).visible = false

    private val (x0, y0) = (aniCoords_Main.last._1 - 100.0, aniCoords_Main.last._2 - 100.0)
    private val sinks = Sink.group ((0, 0),
        ("sinkMain", (x0.toInt, y0.toInt)),
        ("sinkOff1", I210WGAConfig.getOffRampEnd ((w, h), 0)),
        ("sinkOff2", I210WGAConfig.getOffRampEnd ((w, h), 1)),
        ("sinkOff3", I210WGAConfig.getOffRampEnd ((w, h), 2)))

    private val mainlineSources: List [VSource] = builder.buildMainlineSources (this, () => Car (), route, "vsrcML", iArrivalRV)
    private val rampSources: List [VSource]     = builder.buildRampSources (this, () => Car (), centerPos, offsets)
    private val sources: List [VSource]         = mainlineSources ++ rampSources

    // Ramps stay micro: they feed or leave micro segments
    private val ramps: Array [Ramp] = builder.buildRamps (motion, rampSources, ramp_sensors)
    private val offRamps: Array [Ramp] = Array.tabulate (offJuncs.length) { r =>
        new Ramp (s"offRamp${r + 1}", offRamp_sensors(r), sinks(r + 1), motion, RampMode.Off, false, 0.0, 0.0) }
    for r <- ramps ++ offRamps do r.lane.length = I210WGAConfig.RAMP_M   // physics in metres, not drawn pixels

    addComponents (sources, junc.toList ++ ramp_sensors.toList ++ offRamp_sensors.toList, sinks,
                   ramps.toList ++ offRamps.toList, route.mesoLink.flatten.filter (_ != null).toList)
    route.pathway.foreach (addComponent (_))

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Car entity
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val highway_length = junc.length - 1

    case class Car () extends Vehicle ("c", this):

        private var inMicro = false                          // true while the car is in a micro pathway

        override def act (): Unit =
            if subtype < numLanes then                           // mainline entry, subtype = lane
                laneID = subtype
                junc(0).jump ()
                driveHighway (0)
            else                                                 // on-ramp entry
                laneID = numLanes - 1
                val onRamp = ramps(subtype - numLanes)
                driveRamp (onRamp)
                driveHighway (rampJoinSeg(subtype - numLanes))
        end act

        /** Drive from `joinSeg` to the sink, leaving at an off-ramp with its exit fraction.
         *  A merge-lane ramp car waits for merge-lane room first; an Azusa NB car joins the
         *  added lane L5 (no hold).  `driveSegments` joins the micro pathway when a micro
         *  segment comes next.
         */
        private def driveHighway (joinSeg: Int): Unit =
            if joinSeg > 0 then
                val r = subtype - numLanes                       // on-ramp index, On order
                if r != I210WGAConfig.ADDED_RAMP then
                    route.awaitMergeLaneRoom (this, joinSeg)     // held at the ramp end until the merge lane has room
                junc(joinSeg).jump ()                            // then cross the merge junction
                ramps(r).removeFromAlist (this)                  // leave the ramp only now: cars behind line up on it
                laneID = auxLane                                 // join pathway 4: only ramp cars use it
            end if
            var seg    = joinSeg
            var exited = false
            var r      = offJuncs.indexWhere (_ > joinSeg)       // first diverge ahead of the join (-1 if none)
            while ! exited && r >= 0 && r < offJuncs.length do
                val diverge = offJuncs(r)
                driveSegments (seg, diverge)
                val row = getCurrentRow (director.clock) min (nt - 1)
                if laneID == outer && rand.gen < exitFractions(r)(row) then
                    leaveMicro ()                                // leave the mainline at this diverge
                    driveRamp (offRamps(r))
                    sinks(r + 1).leave ()
                    exited = true
                else
                    seg = diverge
                    r  += 1
                end if
            end while
            if ! exited then
                driveSegments (seg, highway_length)
                leaveMicro ()
                sinks.head.leave ()
            end if
        end driveHighway

        /** Drive segments [from, to): meso links or micro pathway, counting at each PeMS
         *  sensor junction.  A car in the added lane L5 only car-follows (no merge rule).
         */
        private def driveSegments (from: Int, to: Int): Unit =
            cfor (from, to) { seg =>
                val inAdded = laneID == auxLane && I210WGAConfig.addedSegs.contains (seg)
                if route.mesoSegs.contains (seg) then            // meso link for this segment
                    leaveMicro ()                                // leave the micro lane BEFORE choosing a lane
                    route.pathway.foreach (_.countToMeso (this)) // micro -> meso handoff, counted by the lane left
                    if seg > 0 && ! inAdded then laneID = route.mergeLaneMove (this, seg)   // merge lane, spread (Route)
                    route.passLaneEnd (this, seg)                // wake a car waiting at a micro lane end just behind
                    route.mesoLink(laneID)(seg).move ()
                else
                    if ! inMicro then
                        val carAhead = route.pathway(laneID).mergeLeaderAt (seg)
                        route.pathway(laneID).joinAt (this, carAhead, seg)
                        if laneID == auxLane then velocity = route.insertionSpeed (this, seg)   // main road speed
                        inMicro = true
                    end if
                    if inAdded then route.pathway(laneID).seg(seg).move ()   // added lane L5: car-follow only
                    else route.driveSegmentMerge (this, seg)                  // merge lane, rule 1, spread, zipper (Route)
                end if
                if junc(seg + 1).name.startsWith ("sensor") then
                    require (laneID < numLanes || junc(seg + 1).name == I210WGAConfig.LANE5_SENSOR,
                             s"$this is in the merge lane at ${junc(seg + 1).name}")
                    if route.mesoSegs.contains (seg) then
                        junc(seg + 1).jump (Some (route.mesoLink(laneID)(seg).density))
                    else junc(seg + 1).jump ()
            }
        end driveSegments

        /** Leave the micro pathway if the car is in one. */
        private def leaveMicro (): Unit =
            if inMicro then
                route.pathway(laneID).removeFromAlist (this)
                inMicro = false
            end if
        end leaveMicro

        private def driveRamp (comp: Component): Unit =
            val r = comp.asInstanceOf [Ramp]
            val carAhead = r.getLast
            r.addToAlist (this, carAhead)
            if r.mode == RampMode.On then
                r.lane.move ()
                disp = min (disp, r.lane.length)            // stand AT the ramp end (the last step overshoots)
                r.to.asInstanceOf [Junction].jump ()
            else                                                 // off-ramp: count the exit at the diverge, then drive off
                r.from.asInstanceOf [Junction].jump ()
                r.lane.move ()
            end if
            if r.mode == RampMode.Off then r.removeFromAlist (this)    // an on-ramp car leaves its ramp on entering pathway 4
        end driveRamp

    end Car

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // RowTimeLoader data access and CalRouteReadings (as I210WGA)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    def getDataDimension: Int = nt

    def getMuForSource (sourceIdx: Int): VectorD =
        RowTimeLoader.getMuForSourceDefault (mainlineArrivalSources, rampArrivalSources, numLanes, nt, sourceIdx)

    private val anchorSpeed = PeMSDataHelper.loadMainlineSensor (demand, 0, demand.window, demand.layout)._2

    def getSpeedMatrix (): MatrixD = anchorSpeed

    def getJunctions: Array [Junction]   = junc
    def getPemsSensorIndices: Array [Int] = pemsToJunc
    def getDemandConfig: PeMSDemand       = demand
    def getDynamicsConfig: DynamicsConfig = dynamics

    /** Report: the PeMS validation report on sensor1-9 (4 lanes).  sensor10 (5 lanes)
     *  is reported per lane by `exportI210WGASensor10` (I210WGAEval).
     */
    override def fini (rep: Int): Unit =
        val report = SimulationReport.fromJunctions (junc, pemsToJunc.init, demand)    // sensor1-9
        report.report ()
        println (s"exits: sinkMain = ${sinks.head.durationStat.num}, " +
                 (1 to offJuncs.length).map (r => s"sinkOff$r = ${sinks(r).durationStat.num}").mkString (", "))
        super.fini (rep)
    end fini

end I210WGA_withMeso

