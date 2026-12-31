//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Sun Oct 25 2026 (rebuilt Wed Dec 30 2026 on the I210WGA_withMeso design)
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    RedwoodCreek101_withMeso: Redwood Creek corridor, mixed resolution.  As
 *           `I210WGA_withMeso`: the segments just before the diverge and just after
 *           each merge stay micro; the rest run as meso links with the IDM-derived diagram.
 */

package scalation
package simulation
package process
package model
package redwood101

import scala.math.min

import scalation.dynamics.IdmFlux
import scalation.mathstat.{MatrixD, VectorD}
import scalation.random.{Sharp, Uniform}
import scalation.{cfor, debugf}
import scalation.simulation.process.config.{CarFollowingModel, DynamicsConfig, PeMSDataHelper, PeMSDemand}
import scalation.simulation.process.*
import scalation.simulation.process.model.calroute101.{CalRouteReadings, SimulationReport, TrafficModelBuilder}

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Run the RedwoodCreek101 mixed model once on the default day, animated.
 *  > runMain scalation.simulation.process.model.redwood101.runRedwoodCreek101_withMeso
 */
@main def runRedwoodCreek101_withMeso (): Unit =
    val model = new RedwoodCreek101_withMeso ()
    model.simulate ()
    model.waitFinished ()
    Model.shutdown ()
end runRedwoodCreek101_withMeso

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** The `RedwoodCreek101_withMeso` class simulates the Redwood Creek corridor with
 *  micro segments at the ramps and meso links elsewhere.  Same lane rules as
 *  `RedwoodCreek101`.
 *
 *  Base segments (`RedwoodCreekConfig.baseSegOf`): 0 warm_up-S1, 1 S1-S2,
 *  2 S2-Whipple off (holds the merge zone), 3 Whipple off-S3 (the lane end),
 *  4 S3-loop on, 5 loop on-S4, 6 S4-diag on, 7 diag on-S5.
 *  Micro: 2, 3, 5, 7 (before the diverge, the lane end, after each merge).
 *  Meso:  0, 1, 4, 6.  Every lane of a segment has the same resolution.
 *  @param name       the name of the model
 *  @param reps       the number of replications
 *  @param animating  whether to animate
 *  @param aniRatio   animation speed ratio
 *  @param day        the PeMS data folder (one of `RedwoodCreekConfig.DAYS`)
 */
class RedwoodCreek101_withMeso (name: String = "RedwoodCreek101_withMeso", reps: Int = 1,
                                animating: Boolean = true, aniRatio: Double = 500.0,
                                val day: String = RedwoodCreekConfig.DEFAULT_DAY)
      extends Model (name, reps, animating, aniRatio)
         with RowTimeLoader
         with CalRouteReadings:

    private val debug = debugf ("RedwoodCreek101_withMeso", false)

    /** Base segments that run as meso links (see the class doc); the rest stay micro. */
    private val BASE_MESO = Set (0, 1, 4, 6)
    val MESO_SEGS: Set [Int] = RedwoodCreekConfig.baseSegOf.indices.filter (s => BASE_MESO.contains (RedwoodCreekConfig.baseSegOf(s))).toSet
    require (RedwoodCreekConfig.mergeSegs.forall (s => ! MESO_SEGS.contains (s)),
             "the merge zone and its lane end must be micro segments")

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Configuration (as RedwoodCreek101)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val builder = new TrafficModelBuilder (RedwoodCreekConfig.network,
                                                   RedwoodCreekConfig.demand (day),
                                                   DynamicsConfig.idmDefault)
    builder.summary ()

    private val network  = builder.getNetwork
    private val demand   = builder.getDemand
    private val dynamics = builder.getDynamics

    private val numLanes    = builder.numLanes                 // 5 lanes
    private val numSegments = builder.numSegments
    private val rampJoinSeg = builder.rampJoinSegments         // on-ramp merge junctions, On order
    private val pemsToJunc  = builder.pemsSensorIndices        // junctions with PeMS sensors (5)
    private val offJunc     = network.ramps.find (_.mode == config.RampMode.Off).get.joinSegment   // Whipple off
    require (rampJoinSeg.forall (s => ! MESO_SEGS.contains (s)), "on-ramps must join micro segments")

    private val nt = RedwoodCreekConfig.N_BINS
    override val rowTimeSlice: Double = demand.window.binSeconds   // 900 s; VSource, Recorder and setTime follow it

    private val mainlineArrivalSources = builder.mainlineArrivalSources
    private val rampArrivalSources     = builder.rampArrivalSources

    private val exitFraction = RedwoodCreekConfig.exitFraction (demand)

    private val auxLane    = RedwoodCreekConfig.AUX_LANE                 // pathway 4: L5
    private val zoneStart  = RedwoodCreekConfig.zoneStartSeg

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
    // Junctions (as RedwoodCreek101)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val (w, h) = RedwoodCreekConfig.CANVAS
    private val aniCoords_Main = RedwoodCreekConfig.getMainlineCoordinates ((w, h))
    private val aniCoords_Ramp = RedwoodCreekConfig.getRampCoordinates ((w, h))
    private val (centerPos, offsets) = RedwoodCreekConfig.getVSourceCenterAndOffsets ((w, h))

    private val juncNames = RedwoodCreekConfig.juncNames     // counting sensors, ramps and lane-change junctions
    require (juncNames.length == aniCoords_Main.length, "junction names and coordinates differ in length")

    // sensor3 records 4 lanes (no L5 there); every other junction 5.
    private val junc = Array.tabulate (juncNames.length) { i =>
        val nl = if juncNames(i) == RedwoodCreekConfig.LANE4_SENSOR then numLanes - 1 else numLanes
        if juncNames(i).startsWith ("onR_merge") then
            new Junction (juncNames(i), xy = aniCoords_Main(i), nt = nt, nl = nl)
        else
            new Junction (juncNames(i), Sharp (0.0), aniCoords_Main(i), nt, nl)
    }

    // Drawing only (as RedwoodCreek101): junctions no car jumps are not drawn; no crossing
    // moves a token to the centre line.
    private val hiddenPrefix = Seq ("lc_", "zone_", "offR_diverge")
    for j <- junc do
        val noJump = hiddenPrefix.exists (p => j.name.startsWith (p))
        if noJump then j.visible = false
        j.drawJump = false
    end for

    private val ramp_sensors = Array.tabulate (aniCoords_Ramp.length) { i =>
        new Junction (s"ramp${i + 1}", xy = aniCoords_Ramp(i), nt = nt, nl = numLanes) }
    private val offRamp_sensor = new Junction ("offR_sensor", Sharp (0.0), RedwoodCreekConfig.getOffRampStart ((w, h)), nt, numLanes)

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Route with meso segments, real lengths, sinks, sources, ramps
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    // The meso links use the IDM diagram of the micro vehicles' own constants (one calibration).
    private val flowDiagram = new IdmFlux (v0 = Vehicle.vmax, tau = Vehicle.T,
                                           s0 = Vehicle.s, len = Vehicle.len, delta = Vehicle.del)

    private val intermediateJunc = junc.slice (1, junc.length - 1)
    private val route = Route ("Rte", numLanes, intermediateJunc, junc(0), junc.last, motion,
                               mesoSegs = MESO_SEGS, flowDiagram = Some (flowDiagram))

    // Physics runs on the real GPS lengths, micro lanes and meso links alike.
    for l <- 0 until numLanes; s <- 0 until numSegments do
        route.pathway(l).seg(s).length = RedwoodCreekConfig.segmentLengthsM(s)
        if route.mesoLink(l)(s) != null then route.mesoLink(l)(s).length = RedwoodCreekConfig.segmentLengthsM(s)

    // Merge zone of L5 before Whipple off (Route's merge-lane rule), zipper at its lane end (micro)
    route.setMergeLayout (auxLane, RedwoodCreekConfig.auxSegs, RedwoodCreekConfig.zoneSegs, RedwoodCreekConfig.SPREAD_DK,
                          RedwoodCreekConfig.SPREAD_WINDOW, RedwoodCreekConfig.B_SAFE, zip = true)

    // Draw L5 only where it exists (drawing only)
    for s <- 0 until numSegments if ! RedwoodCreekConfig.l5Segs.contains (s) do
        route.pathway(auxLane).seg(s).visible = false
        if route.mesoLink(auxLane)(s) != null then route.mesoLink(auxLane)(s).visible = false

    private val (x0, y0) = (aniCoords_Main.last._1 - 100.0, aniCoords_Main.last._2 - 100.0)
    private val sinks = Sink.group ((0, 0),
        ("sinkMain", (x0.toInt, y0.toInt)),
        ("sinkOff",  RedwoodCreekConfig.getOffRampEnd ((w, h))))

    private val mainlineSources: List [VSource] = builder.buildMainlineSources (this, () => Car (), route, "vsrcML", iArrivalRV)
    private val rampSources: List [VSource]     = builder.buildRampSources (this, () => Car (), centerPos, offsets)
    private val sources: List [VSource]         = mainlineSources ++ rampSources

    // Ramps stay micro: they feed or leave micro segments
    private val ramps: Array [Ramp] = builder.buildRamps (motion, rampSources, ramp_sensors)
    private val offRamp = new Ramp ("offRamp1", offRamp_sensor, sinks(1), motion, RampMode.Off, false, 0.0, 0.0)
    for r <- ramps :+ offRamp do r.lane.length = RedwoodCreekConfig.RAMP_M   // physics in metres, not drawn pixels

    addComponents (sources, junc.toList ++ ramp_sensors.toList :+ offRamp_sensor, sinks, ramps.toList :+ offRamp,
                   route.mesoLink.flatten.filter (_ != null).toList)
    route.pathway.foreach (addComponent (_))

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Car entity
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val highway_length = junc.length - 1

    case class Car () extends Vehicle ("c", this):

        private var inMicro = false                          // true while the car is in a micro pathway
        private var exiting = false                          // drawn at the start of the merge zone (L5 only)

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

        /** Drive from `joinSeg` to a sink (as RedwoodCreek101).  A ramp car joins L5's
         *  micro pathway at its junction; `driveSegments` joins the micro pathway when a
         *  micro segment comes next.
         */
        private def driveHighway (joinSeg: Int): Unit =
            if joinSeg > 0 then
                junc(joinSeg).jump ()                            // cross the merge junction
                ramps(subtype - numLanes).removeFromAlist (this) // leave the ramp only now: cars behind line up on it
                laneID = auxLane                                 // join L5
                val carAhead = route.pathway(laneID).mergeLeaderAt (joinSeg)
                route.pathway(laneID).joinAt (this, carAhead, joinSeg)
                velocity = route.insertionSpeed (this, joinSeg)  // enter at the main road speed
                inMicro = true
            end if
            val meetsDiverge = joinSeg < offJunc
            if meetsDiverge then driveSegments (joinSeg, offJunc)
            if meetsDiverge && exiting then
                leaveMicro ()                                    // leave the mainline at Whipple off
                driveRamp (offRamp)
                sinks(1).leave ()
            else
                val from = if meetsDiverge then offJunc else joinSeg
                driveSegments (from, highway_length)
                leaveMicro ()
                sinks.head.leave ()
            end if
        end driveHighway

        /** Drive segments [from, to): meso links or micro pathway, counting at each PeMS
         *  sensor junction.  Lane rules as RedwoodCreek101 (meso: `mergeLaneMove`).
         */
        private def driveSegments (from: Int, to: Int): Unit =
            cfor (from, to) { seg =>
                val inL5 = laneID == auxLane
                if inL5 && seg == zoneStart then
                    val row = getCurrentRow (director.clock) min (nt - 1)
                    exiting = rand.gen < exitFraction(row)
                end if
                val followOnly = seg == 0 || (inL5 && (exiting || ! RedwoodCreekConfig.mergeSegs.contains (seg)))
                if route.mesoSegs.contains (seg) then            // meso link for this segment
                    leaveMicro ()                                // leave the micro lane BEFORE choosing a lane
                    route.pathway.foreach (_.countToMeso (this)) // micro -> meso handoff, counted by the lane left
                    if ! followOnly then laneID = route.mergeLaneMove (this, seg)   // spread (Route)
                    route.passLaneEnd (this, seg)                // wake a car waiting at a micro lane end just behind
                    route.mesoLink(laneID)(seg).move ()
                else
                    if ! inMicro then
                        val carAhead = route.pathway(laneID).mergeLeaderAt (seg)
                        route.pathway(laneID).joinAt (this, carAhead, seg)
                        inMicro = true
                    end if
                    if followOnly then route.pathway(laneID).seg(seg).move ()   // L5 outside the zone, exiting car
                    else route.driveSegmentMerge (this, seg)                     // merge zone, rule 1, spread, zipper (Route)
                end if
                if junc(seg + 1).name.startsWith ("sensor") then
                    require (laneID < numLanes - 1 || junc(seg + 1).name != RedwoodCreekConfig.LANE4_SENSOR,
                             s"$this is in L5 at ${junc(seg + 1).name}")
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
            if r.mode == RampMode.Off then r.removeFromAlist (this)    // an on-ramp car leaves its ramp on entering L5
        end driveRamp

    end Car

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // RowTimeLoader data access and CalRouteReadings (as RedwoodCreek101)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    def getDataDimension: Int = nt

    def getMuForSource (sourceIdx: Int): VectorD =
        RowTimeLoader.getMuForSourceDefault (mainlineArrivalSources, rampArrivalSources, numLanes, nt, sourceIdx)

    private val anchorSpeed = PeMSDataHelper.loadMainlineSensor (demand, 0, demand.window, demand.layout)._2

    def getSpeedMatrix (): MatrixD = anchorSpeed

    def getJunctions: Array [Junction]   = junc
    /** All 5 sensors (sensor3 has 4 lanes; the report takes each sensor's own lane count). */
    def getPemsSensorIndices: Array [Int] = pemsToJunc
    def getDemandConfig: PeMSDemand       = demand
    def getDynamicsConfig: DynamicsConfig = dynamics

    /** Report: the PeMS validation report on all 5 sensors; sensor3 shows its 4 lanes.
     */
    override def fini (rep: Int): Unit =
        val report = SimulationReport.fromJunctions (junc, pemsToJunc, demand)
        report.report ()
        println (s"exits: sinkMain = ${sinks.head.durationStat.num}, sinkOff = ${sinks(1).durationStat.num}")
        super.fini (rep)
    end fini

end RedwoodCreek101_withMeso
