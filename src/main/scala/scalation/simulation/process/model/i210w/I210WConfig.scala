
//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Mon Nov 9 2026
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    I-210 Westbound, Pasadena (Sierra Madre Villa to Hill) corridor
 *           configuration: topology, demand, real segment lengths, screen
 *           coordinates and off-ramp exit fractions.  Built on the
 *           `RedwoodCreekConfig` pattern for 5 lanes, 3 on-ramps and 3 off-ramps,
 *           15-minute PeMS bins (folded from the 5-minute Eaton dump), and one data folder per day.
 */

package scalation
package simulation
package process
package model
package i210w

import scala.collection.mutable.ArrayBuffer

import scalation.LatLong
import scalation.mathstat.VectorD
import scalation.random.Erlang2S
import scalation.simulation.process.config.{ColumnLayout, MainlineSpec, NetworkConfig, PeMSArrivals,
                                            PeMSDataHelper, PeMSDataLoader, PeMSDemand, RampMode,
                                            RampSpec, SensorSpec, TimeWindow}

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** I-210 W Pasadena constants.  Configuration only -- no simulation logic.
 *
 *  Westbound means decreasing postmile (PM).  Detector order along the drive and
 *  the ramp order between detectors follow the PeMS daily flow balance of
 *  2024-12-10 (S1 - SMoff + SMon - SGoff + SGon = 97.7k vs S2 99.0k; S2 vs S3
 *  -1.7%; S3 + ALTon - ALLoff = 98.4k vs S4 94.7k):
 *
 *   warm_up -> S1 -> SMoff -> SMon -> SGoff -> SGon -> S2 -> S3 -> ALTon -> ALLoff -> S4 -> sink
 *             29.17   |        |       28.58    |     28.27  28.03   |       27.64   26.80
 *                  717648   716594   768927  716592              716591  764346
 *
 *  Base junctions: 0 warm_up, 1 sensor1, 2 offR_diverge1, 3 onR_merge1, 4 offR_diverge2,
 *                  5 onR_merge2, 6 sensor2, 7 sensor3, 8 onR_merge3, 9 offR_diverge3, 10 sensor4.
 *  Non-counting lane-change junctions (`lc_*`, `laneEnd*`) lie between them (design
 *  2026-12-02), so the model's junction indices come from `juncNames`, not from this list.
 *
 *  Ramp junctions that share a detector's postmile have no GPS of their own in the
 *  station map.  They are placed along the road by distance from that detector:
 *  SM off 120 m and SM on 240 m past S1, SG on 150 m before S2, Altadena on 150 m
 *  past S3.  Placements are documented assumptions, not measurements.
 *
 *  Not modelled: Hill on-ramp 716588 (joins downstream of S4, the last detector),
 *  the HOV lane, and the dead detectors from Lake downstream.
 */
object I210WConfig:

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // GPS from data/WSC-Pems-Data-Eaton-Fire/.../eaton-i210/station_map.csv
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val sensor1_gps = (34.148074, -118.083770)      // 717649 Sierra Madre Villa, PM 29.17
    private val sgOff_gps   = (34.152365, -118.092642)      // 768927 San Gabriel off,     PM 28.58
    private val sensor2_gps = (34.152727, -118.098063)      // 717644 San Gabriel,         PM 28.27
    private val sensor3_gps = (34.152700, -118.102255)      // 717642 Altadena,            PM 28.03
    private val allenOff_gps = (34.152648, -118.109062)     // 764346 Allen off,           PM 27.64
    private val sensor4_gps = (34.152357, -118.123714)      // 717637 Hill,                PM 26.80

    /** Metres between two GPS points (ScalaTion `LatLong`, great-circle). */
    def metres (p: (Double, Double), q: (Double, Double)): Double =
        new LatLong (p).distance (new LatLong (q))

    /** The point `d` metres from p towards q, along the straight line between them. */
    private def along (p: (Double, Double), q: (Double, Double), d: Double): (Double, Double) =
        val f = d / metres (p, q)
        (p._1 + f * (q._1 - p._1), p._2 + f * (q._2 - p._2))
    end along

    private val WARMUP_M    = 750.0                         // warm-up length, as the other corridors (about 0.0074 deg)
    private val warmup_gps  = along (sensor1_gps, sgOff_gps, -WARMUP_M)            // upstream of S1
    private val smOff_gps   = along (sensor1_gps, sgOff_gps, 120.0)                 // SM off: 120 m past S1
    private val smOn_gps    = along (sensor1_gps, sgOff_gps, 240.0)                 // SM on:  240 m past S1
    private val sgOn_gps    = along (sensor2_gps, sgOff_gps, 150.0)                 // SG on:  150 m before S2
    private val altOn_gps   = along (sensor3_gps, allenOff_gps, 150.0)              // ALT on: 150 m past S3

    /** The ramp and sensor points above, in driving order, and their junction names. */
    private val baseGPS   = Array (warmup_gps, sensor1_gps, smOff_gps, smOn_gps, sgOff_gps, sgOn_gps,
                                   sensor2_gps, sensor3_gps, altOn_gps, allenOff_gps, sensor4_gps)
    private val baseNames = Array ("warm_up", "sensor1", "offR_diverge1", "onR_merge1", "offR_diverge2",
                                   "onR_merge2", "sensor2", "sensor3", "onR_merge3", "offR_diverge3", "sensor4")

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Lane-change junctions and merge lanes (design 2026-12-02).  Cars change lane only
    // at junctions, so non-counting junctions are added between the counting ones.
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    /** Merge-lane length (m) per on-ramp, network.ramps On order.  ASSUMPTION: defaults,
     *  not measured.  San Gabriel on is cut to 100 m so its lane ends 50 m before S2.
     */
    val AUX_M    = Array (200.0, 100.0, 200.0)
    val AUX_STEP = 50.0                                     // a lane-change junction every 50 m along a merge lane

    /** Extra lane-change junctions outside the merge lanes: base segment -> metres from its start. */
    private val spreadM: Map [Int, Seq [Double]] = Map (
        3 -> Seq (350.0, 500.0),                            // SM on   -> SG off  (706 m)
        4 -> Seq (175.0),                                   // SG off  -> SG on   (350 m)
        6 -> Seq (130.0, 260.0),                            // S2      -> S3      (386 m)
        8 -> Seq (340.0),                                   // ALT on  -> Allen   (476 m)
        9 -> (1 to 8).map (_ * 150.0))                      // Allen   -> S4     (1349 m)

    /** Base junctions where an on-ramp merges (3, 5, 8), network.ramps On order. */
    private val mergeBase = baseNames.indices.filter (b => baseNames(b).startsWith ("onR_merge")).toArray

    /** Every junction in driving order: (GPS, name, base segment it lies on). */
    private val juncList: Array [((Double, Double), String, Int)] =
        val out = ArrayBuffer [((Double, Double), String, Int)] ()
        for b <- baseGPS.indices do
            out += ((baseGPS(b), baseNames(b), b))
            if b < baseGPS.length - 1 then
                val len = metres (baseGPS(b), baseGPS(b + 1))
                val r   = mergeBase.indexOf (b)                                   // on-ramp merging here, -1 if none
                val aux = if r < 0 then Seq.empty [Double]
                          else (1 to (AUX_M(r) / AUX_STEP).round.toInt).map (_ * AUX_STEP)
                val pts = (aux ++ spreadM.getOrElse (b, Seq.empty)).distinct.sorted.filter (d => d > 1.0 && d < len - 1.0)
                for d <- pts do
                    val name = if r >= 0 && d == AUX_M(r) then s"laneEnd${r + 1}" else s"lc_${b}_${d.toInt}"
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
    private val onRampGPS   = Array (smOn_gps, sgOn_gps, altOn_gps)                 // in network.ramps On order
    private val offRampGPS  = Array (smOff_gps, sgOff_gps, allenOff_gps)            // in network.ramps Off order

    /** Real length of each segment in metres (segment s runs from junction s to s + 1). */
    val segmentLengthsM: VectorD =
        val n = mainlineGPS.length - 1
        new VectorD (n, Array.tabulate (n) { s => metres (mainlineGPS(s), mainlineGPS(s + 1)) })

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Topology
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    val network: NetworkConfig = NetworkConfig (
        mainline = MainlineSpec (
            id = "I-210-W-Pasadena",
            segments = juncNames.length - 1,
            lanesPerSegment = 5,
            segmentLengths = Some (segmentLengthsM)
        ),
        ramps = List (
            RampSpec ("onramp1",  joinSegment = baseJunc(3), mode = RampMode.On),    // 716594 Sierra Madre on
            RampSpec ("onramp2",  joinSegment = baseJunc(5), mode = RampMode.On),    // 716592 San Gabriel on
            RampSpec ("onramp3",  joinSegment = baseJunc(8), mode = RampMode.On),    // 716591 Altadena on
            RampSpec ("offramp1", joinSegment = baseJunc(2), mode = RampMode.Off),   // 717648 Sierra Madre off
            RampSpec ("offramp2", joinSegment = baseJunc(4), mode = RampMode.Off),   // 768927 San Gabriel off
            RampSpec ("offramp3", joinSegment = baseJunc(9), mode = RampMode.Off)    // 764346 Allen off
        ),
        sensors = List (
            SensorSpec ("sensor1", segment = baseJunc(1)),     // 717649
            SensorSpec ("sensor2", segment = baseJunc(6)),     // 717644
            SensorSpec ("sensor3", segment = baseJunc(7)),     // 717642
            SensorSpec ("sensor4", segment = baseJunc(10))     // 717637
        )
    )

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Merge lanes and spread areas as segment indices (derived from the junction list)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    val ROUTE_LANES = network.mainline.lanesPerSegment + 1  // the 5 PeMS lanes plus the merge lane
    val AUX_LANE    = ROUTE_LANES - 1                        // the merge lane, outside L5 (lane index 4)

    /** Drawing position of each lane, in lane spacings: L1-L5 as the 5-lane road, the merge
     *  lane AUX_DRAW_OFFSET outside L5, close enough that a move into L5 reads as a short step.
     */
    val AUX_DRAW_OFFSET = 0.3                                // 0.3 x 50 px = 15 px beside L5 (pavement is 10 px)
    val DRAWN_SLOT: Array [Double] = Array.tabulate (ROUTE_LANES) { l =>
        if l == AUX_LANE then (AUX_LANE - 1) + AUX_DRAW_OFFSET else l.toDouble }

    // Spread and safety settings.  ASSUMPTION: starting values; dk is to be calibrated on DEFAULT_DAY.
    val SPREAD_DK     = 5.0                                  // veh/km density difference that moves a car inward (1 car in 200 m)
    val SPREAD_WINDOW = 200.0                                // m of lane ahead compared
    val ZONE_UP_M     = 400.0                                // a merge influence area starts this far before the merge
    val ZONE_DOWN_M   = 550.0                                // and ends this far past it (or at the next sensor, if sooner)
    val B_SAFE        = 4.0                                  // m/s^2 braking nobody may exceed because of a lane change

    private val mergeJunc   = mergeBase.map (baseJunc (_))
    private val laneEndJunc = mergeJunc.indices.map (r => juncNames.indexOf (s"laneEnd${r + 1}")).toArray
    private val juncPos     = Array.tabulate (juncNames.length) (j => (0 until j).map (segmentLengthsM(_)).sum)
    private def nextSensor (j: Int): Int = (j + 1 until juncNames.length).find (juncNames(_).startsWith ("sensor")).get

    for r <- mergeJunc.indices do
        require (laneEndJunc(r) > mergeJunc(r) && laneEndJunc(r) < nextSensor (mergeJunc(r)),
                 s"merge lane ${r + 1} must end after its merge and before the next counting sensor")

    /** Segments on which the merge lane exists: from each merge junction to its lane end. */
    val auxSegs: Set [Int] = mergeJunc.indices.flatMap (r => mergeJunc(r) until laneEndJunc(r)).toSet

    /** Segments that start inside a merge influence area: from ZONE_UP_M before a merge to
     *  ZONE_DOWN_M past it, never beyond the next sensor.
     */
    val zoneSegs: Set [Int] = mergeJunc.flatMap { m =>
        (0 until nextSensor (m)).filter (s => juncPos(s) >= juncPos(m) - ZONE_UP_M &&
                                              juncPos(s) <  juncPos(m) + ZONE_DOWN_M) }.toSet

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Time and data: 15-minute bins, 06:00-17:45 (48 rows, as Donald Doyle and Redwood), one folder per day.
    // Built by extractI210WPasadena from the 5-minute Eaton dump; the 5-minute files stay in the
    // folders without the _15min suffix.
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    val BIN_SECONDS = 900.0
    val N_BINS      = 48
    val window: TimeWindow     = TimeWindow (startRow = 0, endRow = N_BINS, binSeconds = BIN_SECONDS)
    val layout: ColumnLayout   = PeMSDataLoader.I210_MainlineLayout            // time, total, avg, 5 flow/speed pairs

    val DAYS = Array ("2024-12-03", "2024-12-10", "2024-12-17")
    val DEFAULT_DAY = "2024-12-03"                          // calibration day; the other two are held out

    def mainlineDir (day: String): String = s"Mainline_VDS_I210W_Pasadena_15min/$day"
    def rampDir (day: String): String     = s"Ramps_VDS_I210W_Pasadena_15min/$day"

    val mainlineFiles = List ("1-717649ML.csv", "2-717644ML.csv", "3-717642ML.csv", "4-717637ML.csv")
    val onRampFiles   = List ("1-716594OR.csv", "2-716592OR.csv", "3-716591OR.csv")      // network.ramps On order
    val offRampFiles  = List ("1-717648FR.csv", "2-768927FR.csv", "3-764346FR.csv")      // network.ramps Off order

    /** Demand: mainline anchor S1 per lane, plus the three on-ramps.  Off-ramps are not sources.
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
    /** Exit fraction per 15-min row for cars in the outer lane (L5) at each off-ramp,
     *  p_r(k) = FR_r(k) / S_up_L5(k), with S_up the last detector upstream of the
     *  diverge: S1 for the Sierra Madre and San Gabriel off-ramps, S3 for Allen.
     *  On 2024-12-10 the median share is 0.28-0.38 and only one bin of one ramp
     *  exceeds 1 (Sierra Madre, 1.36), so the share is capped at 1.
     *  @param dem  the demand (day folder, window and layout)
     *  @return one VectorD per off-ramp, in network.ramps Off order
     */
    def exitFractions (dem: PeMSDemand): Array [VectorD] =
        val outer    = network.mainline.lanesPerSegment - 1                    // L5 (lane 0 = median side)
        val upstream = Array (0, 0, 2)                                          // sensor index per off-ramp
        Array.tabulate (offRampFiles.length) { r =>
            val fr = PeMSDataLoader.loadRampSensor (s"${rampDir (dem.dataDir.split ('/').last)}/${offRampFiles(r)}",
                                                     dem.window)(?, 0)
            val up = PeMSDataHelper.loadMainlineSensor (dem, upstream(r), dem.window, dem.layout)._1(?, outer)
            new VectorD (up.dim, Array.tabulate (up.dim) { k =>
                if up(k) > 0.0 then math.min (fr(k) / up(k), 1.0) else 0.0 })
        }
    end exitFractions

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Screen coordinates (as RedwoodCreekConfig, generalised to 3 on- and 3 off-ramps)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val LANE_GAP   = 50.0                       // Route's default laneGap

    /** Animation canvas (pixels): about 2.3 px per metre of road, so a queued car (5 m long
     *  plus a 2 m gap) is wider than its 14 px icon and a queue draws as a line.  Drawing only.
     */
    val CANVAS: (Int, Int) = (10500, 7000)

    /** Physical length of every on- and off-ramp (m).  ASSUMPTION: the PeMS files carry no
     *  ramp lengths.  The ramp is also drawn at this length, at the road's scale.
     */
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

    /** Mainline junction screen coordinates (drawing only; physics uses segmentLengthsM).
     *  @param dims  screen dimensions (width, height)
     */
    def getMainlineCoordinates (dims: (Double, Double)): Array [(Double, Double)] =
        val coords = new scalation.Coordinates (dims._1, dims._2, mainlineGPS)
        coords.aniCoords.map (a => (a(0), a(1)))
    end getMainlineCoordinates

    /** Point on lane `lane` (0 = median side) at mainline junction m -- Route's drawn
     *  shift for that lane's drawing position (DRAWN_SLOT).
     */
    private def laneAt (dims: (Double, Double), m: Int, lane: Int): (Double, Double) =
        val main     = getMainlineCoordinates (dims)
        val (ux, uy) = unit (main.head, main.last)                         // corridor direction, as Route.calcShift2
        val slots    = DRAWN_SLOT.max.floor.toInt + 1
        val k        = ((slots - 1 - DRAWN_SLOT(lane)) - (slots - 1) / 2.0) * LANE_GAP
        (main(m)._1 + uy * k, main(m)._2 - ux * k)
    end laneAt

    /** On-ramp end points: on the merge lane (drawn just outside L5) at each merge junction. */
    def getRampCoordinates (dims: (Double, Double)): Array [(Double, Double)] =
        onRampGPS.map (gps => laneAt (dims, mainlineGPS.indexOf (gps), AUX_LANE))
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

    /** Off-ramp r start point: on the outer lane at its diverge junction. */
    def getOffRampStart (dims: (Double, Double), r: Int): (Double, Double) =
        laneAt (dims, mainlineGPS.indexOf (offRampGPS(r)), AUX_LANE - 1)
    end getOffRampStart

    /** Off-ramp r end point (where its sink sits): downstream and to the right of the diverge. */
    def getOffRampEnd (dims: (Double, Double), r: Int): (Int, Int) =
        val main     = getMainlineCoordinates (dims)
        val m        = mainlineGPS.indexOf (offRampGPS(r))                 // diverge junction index
        val (ox, oy) = laneAt (dims, m, AUX_LANE - 1)
        val (lx, ly) = unit (main(m), main(m + 1))                         // road direction leaving the diverge
        val fwd      = rampLenPx (dims) * math.cos (RAMP_ANGLE)            // downstream along the road
        val out      = rampLenPx (dims) * math.sin (RAMP_ANGLE)            // out to the right of travel
        ((ox + fwd * lx - out * ly).toInt, (oy + fwd * ly + out * lx).toInt)
    end getOffRampEnd

end I210WConfig


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Print the corridor's junction order, real segment lengths and total length.
 *  > runMain scalation.simulation.process.model.i210w.i210wConfigTest
 */
@main def i210wConfigTest (): Unit =
    val names = I210WConfig.juncNames
    val L = I210WConfig.segmentLengthsM
    println ("I-210 W Pasadena: segment lengths (m)")
    for s <- 0 until L.dim do
        val tag = (if I210WConfig.auxSegs.contains (s) then " merge lane" else "") +
                  (if I210WConfig.zoneSegs.contains (s) then " spread" else "")
        println (f"  seg $s%2d  ${names(s)}%-14s -> ${names(s + 1)}%-14s ${L(s)}%7.1f m$tag")
    val s1s4 = L(1 until L.dim).sum                                              // sensor1 to sensor4, without the warm-up
    println (f"  total ${L.sum}%.0f m, sensor1 to sensor4 $s1s4%.0f m (${s1s4 / 1609.344}%.2f mi)")
end i210wConfigTest
