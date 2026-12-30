
//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Mon Dec 28 2026
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    I210WGA_fullMeso: I-210 W Glendora-Azusa, every segment and ramp a meso
 *           link.  Cloned from `I210W_fullMeso` (Pasadena) with the `I210WGA`
 *           differences (4 lanes, added lane L5 from the Azusa NB on-ramp, sensor10
 *           with 5 lanes).
 */

package scalation
package simulation
package process
package model
package i210wga

import scalation.dynamics.IdmFlux
import scalation.mathstat.{MatrixD, VectorD}
import scalation.random.{Sharp, Uniform}
import scalation.{cfor, debugf}
import scalation.simulation.process.config.{CarFollowingModel, DynamicsConfig, PeMSDataHelper, PeMSDemand}
import scalation.simulation.process.*
import scalation.simulation.process.meso.{RampMeso, RampMesoMode}
import scalation.simulation.process.model.calroute101.{CalRouteReadings, SimulationReport, TrafficModelBuilder}

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Run the I210WGA full-meso model once on the default day, animated.
 *  > runMain scalation.simulation.process.model.i210wga.runI210WGA_fullMeso
 */
@main def runI210WGA_fullMeso (): Unit =
    val model = new I210WGA_fullMeso ()
    model.simulate ()
    model.waitFinished ()
    Model.shutdown ()
end runI210WGA_fullMeso

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** The `I210WGA_fullMeso` class simulates the Glendora-Azusa stretch with meso links
 *  on every segment.  Only the meso links are registered; nothing drives the micro
 *  pathways.  As `I210W_fullMeso`, with the `I210WGA` differences:
 *    - an Azusa NB car joins the added lane L5 and stays in it (no merge rule there)
 *    - sensor10 counts 5 lanes; the PeMS report covers sensor1-9 (I210WGAEval adds sensor10)
 *  A merge-lane car moves into L4 by `Route.mergeLaneMove` (meso: at the lane end it
 *  moves and the link admission waits); the zipper is a micro rule and is off here.
 *  @param name       the name of the model
 *  @param reps       the number of replications
 *  @param animating  whether to animate
 *  @param aniRatio   animation speed ratio
 *  @param day        the PeMS data folder (one of `I210WGAConfig.DAYS`)
 */
class I210WGA_fullMeso (name: String = "I210WGA_fullMeso", reps: Int = 1,
                        animating: Boolean = true, aniRatio: Double = 500.0,
                        val day: String = I210WGAConfig.DEFAULT_DAY)
      extends Model (name, reps, animating, aniRatio)
         with RowTimeLoader
         with CalRouteReadings:

    private val debug = debugf ("I210WGA_fullMeso", false)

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

    if animating && dgAni != null then
        dgAni.setHudModelName (dynamics.carFollowing.toString + " meso")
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
    // Route: every segment meso, real lengths; sinks, sources, meso ramps
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val flowDiagram = new IdmFlux (v0 = Vehicle.vmax, tau = Vehicle.T,
                                           s0 = Vehicle.s, len = Vehicle.len, delta = Vehicle.del)

    private val intermediateJunc = junc.slice (1, junc.length - 1)
    private val route = Route ("Rte", I210WGAConfig.ROUTE_LANES, intermediateJunc, junc(0), junc.last, motion,
                               drawnSlot = I210WGAConfig.DRAWN_SLOT,        // pathway 4 drawn as a full lane outside L4
                               mesoSegs = (0 until numSegments).toSet, flowDiagram = Some (flowDiagram))

    for l <- 0 until I210WGAConfig.ROUTE_LANES; s <- 0 until numSegments do
        route.pathway(l).seg(s).length = I210WGAConfig.segmentLengthsM(s)
        if route.mesoLink(l)(s) != null then route.mesoLink(l)(s).length = I210WGAConfig.segmentLengthsM(s)

    // Merge lanes and merge influence areas (Route's merge-lane rule); the added lane is in
    // auxSegs too (so it has no lane end), but its cars never call the merge rule.
    route.setMergeLayout (auxLane, I210WGAConfig.auxSegs, I210WGAConfig.zoneSegs, I210WGAConfig.SPREAD_DK,
                          I210WGAConfig.SPREAD_WINDOW, I210WGAConfig.B_SAFE)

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

    // Meso ramps: capacity and free speed from the same diagram as the mainline links
    private val ramps: Array [RampMeso] = Array.tabulate (rampSources.length) { r =>
        new RampMeso (s"onRamp${r + 1}", rampSources(r), ramp_sensors(r), I210WGAConfig.RAMP_M,
                      Vehicle.vmax, flowDiagram.q_max * 3600.0, RampMesoMode.On,
                      bend = 0.0, offset = 0.0, flowDiagram = flowDiagram) }
    private val offRamps: Array [RampMeso] = Array.tabulate (offJuncs.length) { r =>
        new RampMeso (s"offRamp${r + 1}", offRamp_sensors(r), sinks(r + 1), I210WGAConfig.RAMP_M,
                      Vehicle.vmax, flowDiagram.q_max * 3600.0, RampMesoMode.Off,
                      bend = 0.0, offset = 0.0, flowDiagram = flowDiagram) }

    addComponents (sources, junc.toList ++ ramp_sensors.toList ++ offRamp_sensors.toList, sinks,
                   ramps.toList ++ offRamps.toList, route.mesoLink.flatten.filter (_ != null).toList)

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Car entity
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val highway_length = junc.length - 1

    case class Car () extends Vehicle ("c", this):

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

        /** Drive from `joinSeg` to the sink, leaving at an off-ramp with its exit fraction. */
        private def driveHighway (joinSeg: Int): Unit =
            if joinSeg > 0 then
                junc(joinSeg).jump ()                            // wait at the merge junction first
                laneID = auxLane                                 // join pathway 4: only ramp cars use it
            end if
            var seg    = joinSeg
            var exited = false
            var r      = offJuncs.indexWhere (_ > joinSeg)
            while ! exited && r >= 0 && r < offJuncs.length do
                val diverge = offJuncs(r)
                driveSegments (seg, diverge)
                val row = getCurrentRow (director.clock) min (nt - 1)
                if laneID == outer && rand.gen < exitFractions(r)(row) then
                    driveRamp (offRamps(r))                      // leave the mainline at this diverge
                    sinks(r + 1).leave ()
                    exited = true
                else
                    seg = diverge
                    r  += 1
                end if
            end while
            if ! exited then
                driveSegments (seg, highway_length)
                sinks.head.leave ()
            end if
        end driveHighway

        /** Drive meso segments [from, to), counting at each PeMS sensor junction.
         *  A car in the added lane L5 keeps its lane (no merge rule, as I210WGA).
         */
        private def driveSegments (from: Int, to: Int): Unit =
            cfor (from, to) { seg =>
                val inAdded = laneID == auxLane && I210WGAConfig.addedSegs.contains (seg)
                if seg > 0 && ! inAdded then laneID = route.mergeLaneMove (this, seg)   // merge lane, spread (Route)
                val link = route.mesoLink(laneID)(seg)
                link.move ()
                if junc(seg + 1).name.startsWith ("sensor") then
                    require (laneID < numLanes || junc(seg + 1).name == I210WGAConfig.LANE5_SENSOR,
                             s"$this is in the merge lane at ${junc(seg + 1).name}")
                    junc(seg + 1).jump (Some (link.density))
            }
        end driveSegments

        private def driveRamp (r: RampMeso): Unit =
            if r.mode == RampMesoMode.On then
                r.drive (this)                                   // drives the ramp link; marks fromRamp
                r.to.asInstanceOf [Junction].jump ()
            else                                                 // off-ramp: count the exit at the diverge, then drive off
                r.from.asInstanceOf [Junction].jump ()
                r.drive (this)
            end if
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

end I210WGA_fullMeso
