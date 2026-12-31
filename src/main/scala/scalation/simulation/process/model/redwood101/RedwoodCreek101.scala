//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Sun Oct 25 2026 (rebuilt Wed Dec 30 2026 on the I210WGA design)
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    RedwoodCreek101: US-101 N Redwood Creek corridor, microscopic (5 lanes,
 *           2 on-ramps, 1 off-ramp, 5 detectors, 15-minute PeMS bins).  Same design
 *           as `I210WGA`: Route's merge rule, rule 1, spread and zipper.
 */

package scalation
package simulation
package process
package model
package redwood101

import scala.math.min

import scalation.mathstat.{MatrixD, VectorD}
import scalation.random.{Sharp, Uniform}
import scalation.{cfor, debugf}
import scalation.simulation.process.config.{CarFollowingModel, DynamicsConfig, PeMSDataHelper, PeMSDemand}
import scalation.simulation.process.*
import scalation.simulation.process.model.calroute101.{CalRouteReadings, SimulationReport, TrafficModelBuilder}

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Run the RedwoodCreek101 micro model once on the default day, animated.
 *  > runMain scalation.simulation.process.model.redwood101.runRedwoodCreek101
 */
@main def runRedwoodCreek101 (): Unit =
    val model = new RedwoodCreek101 ()
    model.simulate ()
    model.waitFinished ()
    Model.shutdown ()
end runRedwoodCreek101

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** The `RedwoodCreek101` class simulates the Redwood Creek corridor.  Same structure
 *  as `I210WGA`; the differences:
 *    - L5 is a full mainline lane up to Whipple off, where it ends: an L5 car draws
 *      exit or through (p = FR / S2 L5) at the start of the merge zone; an exiting car
 *      car-follows to the off-ramp, a through car follows Route's merge rule in the zone
 *      and the zipper at the lane end.  Upstream of the zone an L5 car only car-follows.
 *    - both on-ramps join L5 (the loop ramp adds it) and their cars only car-follow
 *    - sensor3 counts 4 lanes; the PeMS report covers all 5 sensors, each with its own lanes
 *  @param name       the name of the model
 *  @param reps       the number of replications
 *  @param animating  whether to animate
 *  @param aniRatio   animation speed ratio
 *  @param day        the PeMS data folder (one of `RedwoodCreekConfig.DAYS`)
 */
class RedwoodCreek101 (name: String = "RedwoodCreek101", reps: Int = 1,
                       animating: Boolean = true, aniRatio: Double = 500.0,
                       val day: String = RedwoodCreekConfig.DEFAULT_DAY)
      extends Model (name, reps, animating, aniRatio)
         with RowTimeLoader
         with CalRouteReadings:

    private val debug = debugf ("RedwoodCreek101", false)

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Configuration
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val builder = new TrafficModelBuilder (RedwoodCreekConfig.network,
                                                   RedwoodCreekConfig.demand (day),
                                                   DynamicsConfig.idmDefault)
    builder.summary ()

    private val network  = builder.getNetwork                  // topology (segments, lanes, ramps, sensors)
    private val demand   = builder.getDemand                   // PeMS arrivals for this day
    private val dynamics = builder.getDynamics                 // IDM, ODE solver, cfParams

    private val numLanes    = builder.numLanes                 // 5 lanes
    private val numSegments = builder.numSegments
    private val rampJoinSeg = builder.rampJoinSegments         // on-ramp merge junctions, On order
    private val pemsToJunc  = builder.pemsSensorIndices        // junctions with PeMS sensors (5)
    private val offJunc     = network.ramps.find (_.mode == config.RampMode.Off).get.joinSegment   // Whipple off

    // Time: 48 fifteen-minute rows, 06:00-17:45 (RedwoodCreekConfig.N_BINS)
    private val nt = RedwoodCreekConfig.N_BINS
    override val rowTimeSlice: Double = demand.window.binSeconds   // 900 s; VSource, Recorder and setTime follow it

    private val mainlineArrivalSources = builder.mainlineArrivalSources   // 5 sources, one per lane
    private val rampArrivalSources     = builder.rampArrivalSources       // 2 sources, one per on-ramp

    // Exit fraction per row for L5 cars at the start of the merge zone
    private val exitFraction = RedwoodCreekConfig.exitFraction (demand)

    private val auxLane   = RedwoodCreekConfig.AUX_LANE                  // pathway 4: L5
    private val zoneStart = RedwoodCreekConfig.zoneStartSeg

    debug ("init", s"numLanes=$numLanes, numSegments=$numSegments, nt=$nt, offJunc=$offJunc, zoneStart=$zoneStart")
    debug ("init", s"rampJoinSeg=${rampJoinSeg.mkString (",")}, pemsToJunc=${pemsToJunc.mkString (",")}")

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Dynamics - from config
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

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
        dgAni.setHudModelName (dynamics.carFollowing.toString)
        dgAni.setEdgeLabels (false)                       // many segments x 5 lanes: no segment names

    private val rand        = Uniform (0.0, 1.0)
    private val iArrivalRV  = mainlineArrivalSources(0).getDistribution

    setTime (nt * rowTime)

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Animation coordinates and junctions
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val (w, h) = RedwoodCreekConfig.CANVAS
    private val aniCoords_Main = RedwoodCreekConfig.getMainlineCoordinates ((w, h))
    private val aniCoords_Ramp = RedwoodCreekConfig.getRampCoordinates ((w, h))
    private val (centerPos, offsets) = RedwoodCreekConfig.getVSourceCenterAndOffsets ((w, h))

    private val juncNames = RedwoodCreekConfig.juncNames     // counting sensors, ramps and lane-change junctions
    require (juncNames.length == aniCoords_Main.length, "junction names and coordinates differ in length")

    // Mainline junctions and the diverge hold 0 s; on-ramp merges keep the default 1 s.
    // sensor3 records 4 lanes (no L5 there); every other junction 5.
    private val junc = Array.tabulate (juncNames.length) { i =>
        val nl = if juncNames(i) == RedwoodCreekConfig.LANE4_SENSOR then numLanes - 1 else numLanes
        if juncNames(i).startsWith ("onR_merge") then
            new Junction (juncNames(i), xy = aniCoords_Main(i), nt = nt, nl = nl)
        else
            new Junction (juncNames(i), Sharp (0.0), aniCoords_Main(i), nt, nl)
    }

    // Drawing only (as I210WGA): junctions no car jumps are not drawn; no crossing
    // moves a token to the centre line.
    private val hiddenPrefix = Seq ("lc_", "zone_", "offR_diverge")
    for j <- junc do
        val noJump = hiddenPrefix.exists (p => j.name.startsWith (p))
        if noJump then j.visible = false
        j.drawJump = false
    end for

    // On-ramp sensors (merge points) and the off-ramp sensor (where the off-ramp starts, on L5)
    private val ramp_sensors = Array.tabulate (aniCoords_Ramp.length) { i =>
        new Junction (s"ramp${i + 1}", xy = aniCoords_Ramp(i), nt = nt, nl = numLanes) }
    private val offRamp_sensor = new Junction ("offR_sensor", Sharp (0.0), RedwoodCreekConfig.getOffRampStart ((w, h)), nt, numLanes)

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Route (with real segment lengths), sinks, sources, ramps
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val intermediateJunc = junc.slice (1, junc.length - 1)
    private val route = Route ("Rte", numLanes, intermediateJunc, junc(0), junc.last, motion)

    // Physics runs on the real GPS lengths, not the drawn ones.
    for l <- 0 until numLanes; s <- 0 until numSegments do
        route.pathway(l).seg(s).length = RedwoodCreekConfig.segmentLengthsM(s)

    // Merge zone of L5 before Whipple off (Route's merge-lane rule), zipper at its lane end
    route.setMergeLayout (auxLane, RedwoodCreekConfig.auxSegs, RedwoodCreekConfig.zoneSegs, RedwoodCreekConfig.SPREAD_DK,
                          RedwoodCreekConfig.SPREAD_WINDOW, RedwoodCreekConfig.B_SAFE, zip = true)

    // Draw L5 only where it exists (drawing only)
    for s <- 0 until numSegments if ! RedwoodCreekConfig.l5Segs.contains (s) do
        route.pathway(auxLane).seg(s).visible = false

    private val (x0, y0) = (aniCoords_Main.last._1 - 100.0, aniCoords_Main.last._2 - 100.0)
    private val sinks = Sink.group ((0, 0),
        ("sinkMain", (x0.toInt, y0.toInt)),
        ("sinkOff",  RedwoodCreekConfig.getOffRampEnd ((w, h))))

    private val mainlineSources: List [VSource] = builder.buildMainlineSources (this, () => Car (), route, "vsrcML", iArrivalRV)
    private val rampSources: List [VSource]     = builder.buildRampSources (this, () => Car (), centerPos, offsets)
    private val sources: List [VSource]         = mainlineSources ++ rampSources

    private val ramps: Array [Ramp] = builder.buildRamps (motion, rampSources, ramp_sensors)
    private val offRamp = new Ramp ("offRamp1", offRamp_sensor, sinks(1), motion, RampMode.Off, false, 0.0, 0.0)
    for r <- ramps :+ offRamp do r.lane.length = RedwoodCreekConfig.RAMP_M   // physics in metres, not drawn pixels

    addComponents (sources, junc.toList ++ ramp_sensors.toList :+ offRamp_sensor, sinks, ramps.toList :+ offRamp)
    route.pathway.foreach (addComponent (_))

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Car entity
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val highway_length = junc.length - 1               // number of segments

    case class Car () extends Vehicle ("c", this):

        private var exiting = false                          // drawn at the start of the merge zone (L5 only)

        override def act (): Unit =
            if subtype < numLanes then                           // mainline entry, subtype = lane
                laneID = subtype
                junc(0).jump ()
                val carAhead = route.pathway(laneID).getLast
                route.pathway(laneID).joinAt (this, carAhead, 0)
                driveHighway (0)
            else                                                 // on-ramp entry
                laneID = numLanes - 1
                val onRamp = ramps(subtype - numLanes)
                driveRamp (onRamp)
                driveHighway (rampJoinSeg(subtype - numLanes))
        end act

        /** Drive from `joinSeg` to a sink.  A ramp car joins L5 at its junction (no hold:
         *  L5 is a lane, not a merge lane) and never meets the diverge.  A mainline car
         *  drives to Whipple off, where it leaves if it drew exit in the merge zone.
         */
        private def driveHighway (joinSeg: Int): Unit =
            if joinSeg > 0 then
                junc(joinSeg).jump ()                            // cross the merge junction
                ramps(subtype - numLanes).removeFromAlist (this) // leave the ramp only now: cars behind line up on it
                laneID = auxLane                                 // join L5
                val carAhead = route.pathway(laneID).mergeLeaderAt (joinSeg)
                route.pathway(laneID).joinAt (this, carAhead, joinSeg)
                velocity = route.insertionSpeed (this, joinSeg)  // enter at the main road speed
            end if
            val meetsDiverge = joinSeg < offJunc
            if meetsDiverge then driveSegments (joinSeg, offJunc)
            if meetsDiverge && exiting then
                route.pathway(laneID).removeFromAlist (this)     // leave the mainline at Whipple off
                driveRamp (offRamp)
                sinks(1).leave ()
            else
                val from = if meetsDiverge then offJunc else joinSeg
                driveSegments (from, highway_length)
                route.pathway(laneID).removeFromAlist (this)     // leave the mainline at the end of the corridor
                sinks.head.leave ()
            end if
        end driveHighway

        /** Drive mainline segments [from, to), counting at each PeMS sensor junction.
         *  An L5 car only car-follows, except a through car in the merge zone and at the
         *  lane end (Route's merge rule and zipper); every other car follows Route's
         *  merge-layout rules (rule 1, spread).
         */
        private def driveSegments (from: Int, to: Int): Unit =
            cfor (from, to) { seg =>
                val inL5 = laneID == auxLane
                if inL5 && seg == zoneStart then
                    val row = getCurrentRow (director.clock) min (nt - 1)
                    exiting = rand.gen < exitFraction(row)
                end if
                val followOnly = seg == 0 || (inL5 && (exiting || ! RedwoodCreekConfig.mergeSegs.contains (seg)))
                if followOnly then route.pathway(laneID).seg(seg).move ()   // warm-up, L5 outside the zone, exiting car
                else route.driveSegmentMerge (this, seg)                     // merge zone, rule 1, spread, zipper (Route)
                if junc(seg + 1).name.startsWith ("sensor") then
                    require (laneID < numLanes - 1 || junc(seg + 1).name != RedwoodCreekConfig.LANE4_SENSOR,
                             s"$this is in L5 at ${junc(seg + 1).name}")
                    junc(seg + 1).jump ()
            }
        end driveSegments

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
    // RowTimeLoader data access
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    def getDataDimension: Int = nt

    def getMuForSource (sourceIdx: Int): VectorD =
        RowTimeLoader.getMuForSourceDefault (mainlineArrivalSources, rampArrivalSources, numLanes, nt, sourceIdx)

    private val anchorSpeed = PeMSDataHelper.loadMainlineSensor (demand, 0, demand.window, demand.layout)._2

    def getSpeedMatrix (): MatrixD = anchorSpeed

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // CalRouteReadings
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    def getJunctions: Array [Junction]   = junc
    /** All 5 sensors (sensor3 has 4 lanes; the report takes each sensor's own lane count). */
    def getPemsSensorIndices: Array [Int] = pemsToJunc
    def getDemandConfig: PeMSDemand       = demand
    def getDynamicsConfig: DynamicsConfig = dynamics

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Report: the PeMS validation report on all 5 sensors; sensor3 shows its 4 lanes.
     */
    override def fini (rep: Int): Unit =
        val report = SimulationReport.fromJunctions (junc, pemsToJunc, demand)
        report.report ()
        println (s"exits: sinkMain = ${sinks.head.durationStat.num}, sinkOff = ${sinks(1).durationStat.num}")
        super.fini (rep)
    end fini

end RedwoodCreek101
