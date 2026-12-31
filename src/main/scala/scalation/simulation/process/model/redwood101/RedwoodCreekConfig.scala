//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Sun Oct 25 2026 (rebuilt Wed Dec 30 2026 from data/US101N_Redwood)
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    Redwood Creek (US-101 N) corridor configuration: topology, demand, real
 *           segment lengths, screen coordinates and off-ramp exit fraction.  Built
 *           on the `I210WGAConfig` pattern from the PeMS station map and the
 *           2019-02-12 detector files in data/US101N_Redwood.
 */

package scalation
package simulation
package process
package model
package redwood101

import scala.collection.mutable.ArrayBuffer

import scalation.LatLong
import scalation.mathstat.VectorD
import scalation.random.Erlang2S
import scalation.simulation.process.config.{ColumnLayout, MainlineSpec, NetworkConfig, PeMSArrivals,
                                            PeMSDataHelper, PeMSDataLoader, PeMSDemand, RampMode,
                                            RampSpec, SensorSpec, TimeWindow}

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Redwood Creek constants.  Configuration only -- no simulation logic.
 *
 *  Northbound means increasing postmile.  Order and positions from station_map.csv;
 *  PeMS day totals of 2019-02-12 (06:00-17:45) confirm the order:
 *  S2 75,605 - Whipple off 7,788 = 67,817 vs S3 68,317;  S3 + loop on 11,788 = 80,105
 *  vs S4 80,224;  S4 + diag on 811 = 81,035 vs S5 80,612.
 *
 *   warm_up -> S1 -> S2 -> [merge zone] -> Whipple off -> S3 -> loop on -> S4 -> diag on -> S5 -> sink
 *
 *  Base junctions: 0 warm_up, 1 sensor1, 2 sensor2, 3 offR_diverge, 4 sensor3,
 *                  5 onR_merge1 (loop), 6 sensor4, 7 onR_merge2 (diag), 8 sensor5.
 *  Non-counting junctions (`zone_*`, `lc_*`) lie between them, so the model's junction
 *  indices come from `juncNames`, not from this list.
 *
 *  Lanes: 5 PeMS lanes at S1, S2, S4, S5; S3 has 4.  Pathway 4 (L5):
 *    - S1 to Whipple off: a full mainline lane.  It ends at the off-ramp: an L5 car draws
 *      exit or through at the start of the merge zone; a through car moves into L4 in the
 *      zone (Route's merge rule), the zipper takes the rest at the lane end.
 *    - Whipple off to the loop on-ramp: absent.
 *    - loop on-ramp to the end: the added lane (S4 L5 11,923 vs loop on 11,788).  Loop and
 *      diag on-ramp cars join it and only car-follow (as GA's Azusa NB cars).
 *  Route's `auxSegs` is the merge zone only, so the lane end is at Whipple off.
 */
object RedwoodCreekConfig:

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // GPS from data/US101N_Redwood/station_map.csv
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val sensor1_gps    = (37.491812, -122.219838)    // 404531 S of Maple St OC,  PM 408.017 (L4 imputed)
    private val sensor2_gps    = (37.494320, -122.225804)    // 404532 N of Redwood Creek, PM 408.387
    private val whippleOff_gps = (37.495982, -122.231643)    // 410094 Whipple Ave off,    PM 408.727
    private val sensor3_gps    = (37.496129, -122.232158)    // 401834 Whipple rm-n-loop,  PM 408.757 (4 lanes)
    private val sensor4_gps    = (37.496527, -122.233527)    // 401833 Whipple rm-n-diag,  PM 408.837
    private val diagOn_gps     = (37.496577, -122.233697)    // 410093 Whipple on diag,    PM 408.847
    private val sensor5_gps    = (37.505142, -122.246392)    // 401929 Oppo Brittan Ave,   PM 409.813

    // ASSUMPTION: PeMS lists 401929 today as southbound with 6 lanes; the 2019 file has it
    // northbound with 5.  Its listed GPS is used, but may not be its 2019 position.

    /** Metres between two GPS points (ScalaTion `LatLong`, great-circle). */
    def metres (p: (Double, Double), q: (Double, Double)): Double =
        new LatLong (p).distance (new LatLong (q))

    /** The point `d` metres from p towards q, along the straight line between them. */
    private def along (p: (Double, Double), q: (Double, Double), d: Double): (Double, Double) =
        val f = d / metres (p, q)
        (p._1 + f * (q._1 - p._1), p._2 + f * (q._2 - p._2))
    end along

    private val WARMUP_M = 750.0                                               // warm-up length, as GA
    private val warmup_gps = along (sensor1_gps, sensor2_gps, -WARMUP_M)       // upstream of S1

    /** ASSUMPTION: the loop on-ramp (410095, PM 408.747) joins 20 m past S3.  Its postmile
     *  puts it 16 m before S3, but S3 counts 4 lanes and the ramp's cars first show at S4.
     */
    private val LOOP_PAST_S3_M = 20.0
    private val loopOn_gps = along (sensor3_gps, sensor4_gps, LOOP_PAST_S3_M)

    /** The ramp and sensor points above, in driving order, and their junction names. */
    private val baseGPS   = Array (warmup_gps, sensor1_gps, sensor2_gps, whippleOff_gps, sensor3_gps,
                                   loopOn_gps, sensor4_gps, diagOn_gps, sensor5_gps)
    private val baseNames = Array ("warm_up", "sensor1", "sensor2", "offR_diverge", "sensor3",
                                   "onR_merge1", "sensor4", "onR_merge2", "sensor5")

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Merge zone and lane-change junctions.  Cars change lane only at junctions,
    // so non-counting junctions are added between the counting ones.
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    /** Length of the merge zone before Whipple off, where an L5 through car may move into
     *  L4 (m).  ASSUMPTION: PeMS gives no length; GA's longest merge lane.
     */
    val ZONE_M    = 200.0
    val ZONE_STEP = 50.0                                    // a lane-change junction every 50 m in the zone
    require ((ZONE_M / ZONE_STEP).isWhole, "the merge zone must be a multiple of ZONE_STEP")

    /** Lane-change junctions outside the zone: one every LC_STEP metres of a base segment,
     *  at least LC_CLEAR from its ends and from a zone junction.  ASSUMPTION: GA's values.
     */
    val LC_STEP  = 150.0
    val LC_CLEAR = 20.0

    private val offBase = baseNames.indexOf ("offR_diverge")
    private val zoneBase = offBase - 1                     // the zone lies on base segment S2 -> Whipple off

    /** Every junction in driving order: (GPS, name, base segment it lies on). */
    private val juncList: Array [((Double, Double), String, Int)] =
        val out = ArrayBuffer [((Double, Double), String, Int)] ()
        for b <- baseGPS.indices do
            out += ((baseGPS(b), baseNames(b), b))
            if b < baseGPS.length - 1 then
                val len  = metres (baseGPS(b), baseGPS(b + 1))
                val zone = if b != zoneBase then Seq.empty [Double]
                           else (0 until (ZONE_M / ZONE_STEP).round.toInt).map (k => len - ZONE_M + k * ZONE_STEP)
                val lc   = if b == 0 then Seq.empty [Double]                     // warm-up: no lane changes
                           else (1 to (len / LC_STEP).toInt).map (_ * LC_STEP)
                                    .filter (d => zone.forall (z => math.abs (d - z) >= LC_CLEAR))
                val pts  = (zone ++ lc).distinct.sorted.filter (d => d >= LC_CLEAR && d <= len - LC_CLEAR)
                for d <- pts do
                    val name = if zone.contains (d) then s"zone_${b}_${d.toInt}" else s"lc_${b}_${d.toInt}"
                    out += ((along (baseGPS(b), baseGPS(b + 1), d), name, b))
            end if
        end for
        out.toArray
    end juncList

    private val mainlineGPS = juncList.map (_._1)

    /** Junction names in driving order; only the `sensor*` junctions count. */
    val juncNames: Array [String] = juncList.map (_._2)

    /** Junction index of each base junction (base point b is the first entry with base b). */
    private val baseJunc: Array [Int] = baseGPS.indices.map (b => juncList.indexWhere (_._3 == b)).toArray

    /** Base segment each segment lies on (segment s runs from junction s to s + 1). */
    val baseSegOf: Array [Int] = juncList.init.map (_._3)
    private val onRampGPS = Array (loopOn_gps, diagOn_gps)               // network.ramps On order

    /** Real length of each segment in metres (segment s runs from junction s to s + 1). */
    val segmentLengthsM: VectorD =
        val n = mainlineGPS.length - 1
        new VectorD (n, Array.tabulate (n) { s => metres (mainlineGPS(s), mainlineGPS(s + 1)) })

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Topology
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    val network: NetworkConfig = NetworkConfig (
        mainline = MainlineSpec (
            id = "US-101-N-RedwoodCreek",
            segments = juncNames.length - 1,
            lanesPerSegment = 5,
            segmentLengths = Some (segmentLengthsM)
        ),
        ramps = List (
            RampSpec ("onramp1",  joinSegment = baseJunc(5), mode = RampMode.On),     // 410095 Whipple on loop (adds L5)
            RampSpec ("onramp2",  joinSegment = baseJunc(7), mode = RampMode.On),     // 410093 Whipple on diag (joins L5)
            RampSpec ("offramp1", joinSegment = baseJunc(3), mode = RampMode.Off)     // 410094 Whipple off
        ),
        sensors = List (
            SensorSpec ("sensor1", segment = baseJunc(1)),     // 404531
            SensorSpec ("sensor2", segment = baseJunc(2)),     // 404532
            SensorSpec ("sensor3", segment = baseJunc(4)),     // 401834 (4 lanes)
            SensorSpec ("sensor4", segment = baseJunc(6)),     // 401833
            SensorSpec ("sensor5", segment = baseJunc(8))      // 401929
        )
    )

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Lanes as segment indices (derived from the junction list)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    val NUM_LANES = network.mainline.lanesPerSegment       // L1-L5
    val AUX_LANE  = NUM_LANES - 1                           // pathway 4: L5

    /** The detector that counts 4 lanes (no L5 at Whipple off - loop on). */
    val LANE4_SENSOR = "sensor3"

    // Spread and safety settings.  ASSUMPTION: GA's starting values, not calibrated here.
    val SPREAD_DK     = 5.0                                 // veh/km density difference that moves a car inward
    val SPREAD_WINDOW = 200.0                               // m of lane ahead compared
    val B_SAFE        = 4.0                                 // m/s^2 braking nobody may exceed because of a lane change

    private val offJunc   = baseJunc(offBase)
    private val zoneStart = juncNames.indexWhere (_.startsWith ("zone_"))
    private val loopJunc  = baseJunc(5)
    require (zoneStart > 0 && zoneStart < offJunc, "the merge zone must lie before Whipple off")

    /** Segment at whose start an L5 car draws exit or through. */
    val zoneStartSeg: Int = zoneStart

    /** Segments of the merge zone (Route's merge lane): Route's lane end is then the first
     *  segment past Whipple off.
     */
    val auxSegs: Set [Int] = (zoneStart until offJunc).toSet

    /** Segments on which an L5 through car follows Route's merge rule: the zone and the lane end. */
    val mergeSegs: Set [Int] = auxSegs + offJunc

    /** Segments that start inside the merge influence area (spread): the zone itself, so
     *  the full L5 upstream of it never counts as L4 demand.  ASSUMPTION.
     */
    val zoneSegs: Set [Int] = auxSegs

    /** Segments on which L5 exists (drawing only): up to Whipple off, then from the loop on-ramp. */
    val l5Segs: Set [Int] = ((0 until offJunc) ++ (loopJunc until juncNames.length - 1)).toSet

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Time and data: 15-minute bins, 06:00-17:45 (48 rows), one folder per day.
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    val BIN_SECONDS = 900.0
    val N_BINS      = 48
    val window: TimeWindow = TimeWindow (startRow = 0, endRow = N_BINS, binSeconds = BIN_SECONDS)

    /** Columns: time, total, avg, then flow/speed pairs per lane (col 3 = L1 flow). */
    val layout: ColumnLayout = PeMSDataLoader.I210_MainlineLayout       // 5 lanes, mph -> m/s; S3 uses its first 4

    val DAYS = Array ("2019-02-12")
    val DEFAULT_DAY = "2019-02-12"

    def mainlineDir (day: String): String = s"US101N_Redwood/Mainline_VDS_US101N_Redwood_15min/$day"
    def rampDir (day: String): String     = s"US101N_Redwood/Ramps_VDS_US101N_Redwood_15min/$day"

    val mainlineFiles = List ("1-404531ML.csv", "2-404532ML.csv", "3-401834ML.csv", "4-401833ML.csv", "5-401929ML.csv")
    val onRampFiles   = List ("2-410095OR.csv", "4-410093OR.csv")              // network.ramps On order
    val offRampFile   = "2-410094FR.csv"

    /** Demand: mainline anchor S1 per lane, plus the two on-ramps.  The off-ramp is not a source.
     *  @param day  the data folder (one of DAYS)
     *  @param tau  the Erlang2S shift for mainline arrivals
     */
    def demand (day: String = DEFAULT_DAY, tau: Double = 0.6): PeMSDemand = PeMSDemand (
        mainline = PeMSArrivals (mainlineFiles.head, Erlang2S (tau), perLane = true),
        ramps    = onRampFiles.map (f => PeMSArrivals (f, Erlang2S (4.0), perLane = false)),
        dataDir  = mainlineDir (day),
        window   = window,
        layout   = layout)

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    /** Exit fraction per 15-min row for L5 cars at the start of the merge zone:
     *  p(k) = FR(k) / S2_L5(k), S2 the last detector before the zone.  L5 ends at the
     *  off-ramp (S3 has 4 lanes) and no lane rule moves a car into L5, so every exiting
     *  car comes from S2's L5.  Fails loudly if S2 L5 is 0 or FR exceeds it in any bin.
     *  @param dem  the demand (day folder, window and layout)
     */
    def exitFraction (dem: PeMSDemand): VectorD =
        val fr = PeMSDataLoader.loadRampSensor (s"${rampDir (dem.dataDir.split ('/').last)}/$offRampFile", dem.window)(?, 0)
        val s2 = PeMSDataHelper.loadMainlineSensor (dem, 1, dem.window, dem.layout)._1(?, AUX_LANE)
        require (fr.dim == s2.dim, s"off-ramp ${fr.dim} rows vs S2 ${s2.dim} rows")
        val n = s2.dim
        new VectorD (n, Array.tabulate (n) { k =>
            require (s2(k) > 0.0 && fr(k) <= s2(k), s"row $k: FR ${fr(k)} vs S2 L5 ${s2(k)}")
            fr(k) / s2(k) })
    end exitFraction

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Screen coordinates (as I210WGAConfig, for 2 on-ramps and 1 off-ramp)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val LANE_GAP = 50.0                         // Route's default laneGap

    /** Animation canvas (pixels): about 2.3 px per metre of road, as GA.  Drawing only. */
    val CANVAS: (Int, Int) = (8000, 4000)

    /** Physical length of every on- and off-ramp (m).  ASSUMPTION: the PeMS files carry no ramp lengths. */
    val RAMP_M = 150.0

    /** Pixels per metre of the mainline drawing on a canvas of size `dims` (first to last junction). */
    def pxPerMetre (dims: (Double, Double)): Double =
        val main = getMainlineCoordinates (dims)
        math.hypot (main.last._1 - main.head._1, main.last._2 - main.head._2) /
            metres (mainlineGPS.head, mainlineGPS.last)
    end pxPerMetre

    /** Drawn ramp length (pixels): RAMP_M at the road's scale. */
    private def rampLenPx (dims: (Double, Double)): Double = RAMP_M * pxPerMetre (dims)
    private val RAMP_ANGLE = math.toRadians (15.0)      // angle between ramp and road: shallow

    /** Unit vector from p to q. */
    private def unit (p: (Double, Double), q: (Double, Double)): (Double, Double) =
        val (dx, dy) = (q._1 - p._1, q._2 - p._2)
        val hyp = math.hypot (dx, dy).max (1.0)
        (dx / hyp, dy / hyp)
    end unit

    /** Mainline junction screen coordinates (drawing only; physics uses segmentLengthsM). */
    def getMainlineCoordinates (dims: (Double, Double)): Array [(Double, Double)] =
        val coords = new scalation.Coordinates (dims._1, dims._2, mainlineGPS)
        coords.aniCoords.map (a => (a(0), a(1)))
    end getMainlineCoordinates

    /** Point on the outer lane L5 at mainline junction m -- Route's shift for lane NUM_LANES - 1. */
    private def outerLaneAt (dims: (Double, Double), m: Int): (Double, Double) =
        val main     = getMainlineCoordinates (dims)
        val (ux, uy) = unit (main.head, main.last)                         // corridor direction, as Route.calcShift2
        val outer    = (NUM_LANES - 1) / 2.0 * LANE_GAP
        (main(m)._1 - uy * outer, main(m)._2 + ux * outer)
    end outerLaneAt

    /** On-ramp end points: on L5 at each merge junction. */
    def getRampCoordinates (dims: (Double, Double)): Array [(Double, Double)] =
        onRampGPS.map (gps => outerLaneAt (dims, mainlineGPS.indexOf (gps)))
    end getRampCoordinates

    /** VSource center position and offsets (offsets(0) mainline, then one per on-ramp). */
    def getVSourceCenterAndOffsets (dims: (Double, Double)): ((Int, Int), Array [(Int, Int)]) =
        val main  = getMainlineCoordinates (dims)
        val ramps = getRampCoordinates (dims)
        val centerPos = ((main(0)._1 - 50.0).toInt, (main(0)._2 + 50.0).toInt)
        val offsets = new Array [(Int, Int)] (1 + ramps.length)
        offsets(0) = (0, 0)
        for r <- ramps.indices do
            val m        = mainlineGPS.indexOf (onRampGPS(r))              // merge junction index
            val (lx, ly) = unit (main(m - 1), main(m))                     // road direction where this ramp joins
            val back     = rampLenPx (dims) * math.cos (RAMP_ANGLE)        // upstream along the road
            val out      = rampLenPx (dims) * math.sin (RAMP_ANGLE)        // out to the right of travel
            val sourceX  = ramps(r)._1 - back * lx - out * ly
            val sourceY  = ramps(r)._2 - back * ly + out * lx
            offsets(r + 1) = ((sourceX - centerPos._1).toInt, (sourceY - centerPos._2).toInt)
        end for
        (centerPos, offsets)
    end getVSourceCenterAndOffsets

    /** Off-ramp start point: on L5 at the diverge junction (as the on-ramps end). */
    def getOffRampStart (dims: (Double, Double)): (Double, Double) =
        outerLaneAt (dims, mainlineGPS.indexOf (whippleOff_gps))
    end getOffRampStart

    /** Off-ramp end point (where its sink sits): downstream and to the right of the diverge. */
    def getOffRampEnd (dims: (Double, Double)): (Int, Int) =
        val main     = getMainlineCoordinates (dims)
        val m        = mainlineGPS.indexOf (whippleOff_gps)                // diverge junction index
        val (ox, oy) = outerLaneAt (dims, m)
        val (lx, ly) = unit (main(m), main(m + 1))                         // road direction leaving the diverge
        val fwd      = rampLenPx (dims) * math.cos (RAMP_ANGLE)            // downstream along the road
        val out      = rampLenPx (dims) * math.sin (RAMP_ANGLE)            // out to the right of travel
        ((ox + fwd * lx - out * ly).toInt, (oy + fwd * ly + out * lx).toInt)
    end getOffRampEnd

end RedwoodCreekConfig


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Print the corridor's junction order, real segment lengths and total length.
 *  > runMain scalation.simulation.process.model.redwood101.redwoodConfigTest
 */
@main def redwoodConfigTest (): Unit =
    val names = RedwoodCreekConfig.juncNames
    val L = RedwoodCreekConfig.segmentLengthsM
    println ("US-101 N Redwood Creek: segment lengths (m)")
    for s <- 0 until L.dim do
        val tag = (if RedwoodCreekConfig.auxSegs.contains (s) then " merge zone"
                   else if ! RedwoodCreekConfig.l5Segs.contains (s) then " no L5" else "")
        println (f"  seg $s%2d  ${names(s)}%-14s -> ${names(s + 1)}%-14s ${L(s)}%7.1f m$tag")
    val s1s5 = L(1 until L.dim).sum                                              // sensor1 to sensor5, without the warm-up
    println (f"  total ${L.sum}%.0f m, sensor1 to sensor5 $s1s5%.0f m (${s1s5 / 1609.344}%.2f mi)")
end redwoodConfigTest

