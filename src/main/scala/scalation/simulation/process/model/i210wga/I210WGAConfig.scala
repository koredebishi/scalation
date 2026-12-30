
//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Mon Dec 28 2026
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    I-210 Westbound, Glendora-Azusa (Sunflower Ave to Azusa 1) corridor
 *           configuration: topology, demand, real segment lengths, screen
 *           coordinates and off-ramp exit fractions.  Cloned from `I210WConfig`
 *           (Pasadena) for 4 lanes, 10 detectors, 4 on-ramps and 3 off-ramps, with
 *           a fifth lane added by the Azusa NB on-ramp (as Redwood's L5 restart).
 */

package scalation
package simulation
package process
package model
package i210wga

import scala.collection.mutable.ArrayBuffer

import scalation.LatLong
import scalation.mathstat.{VectorD, VectorI}
import scalation.random.Erlang2S
import scalation.simulation.process.config.{ColumnLayout, MainlineSpec, NetworkConfig, PeMSArrivals,
                                            PeMSDataHelper, PeMSDataLoader, PeMSDemand, RampMode,
                                            RampSpec, SensorSpec, TimeWindow}

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** I-210 W Glendora-Azusa constants.  Configuration only -- no simulation logic.
 *
 *  Westbound means decreasing postmile (PM).  Ramp order between detectors follows
 *  the PeMS daily flow balance of 2024-12-03 (06:00-18:00):
 *
 *   warm_up -> S1 -> S2 -> S3 -> S4 -> GRoff -> GNBon -> S5 -> GSBon -> S6 -> C2off
 *           -> S7 -> Con -> S8 -> S9 -> AZoff -> AZon -> S10 -> sink
 *
 *  Base junctions: 0 warm_up, 1 sensor1, 2 sensor2, 3 sensor3, 4 sensor4, 5 offR_diverge1,
 *                  6 onR_merge1, 7 sensor5, 8 onR_merge2, 9 sensor6, 10 offR_diverge2,
 *                  11 sensor7, 12 onR_merge3, 13 sensor8, 14 sensor9, 15 offR_diverge3,
 *                  16 onR_merge4, 17 sensor10.
 *  Non-counting lane-change junctions (`lc_*`, `laneEnd*`) lie between them, so the
 *  model's junction indices come from `juncNames`, not from this list.
 *
 *  Lanes: 4 PeMS lanes on S1-S9; S10 has 5.  S10 lane 5 carries 5,938 veh (06-18)
 *  and the Azusa NB on-ramp 6,110, so lane 5 is the ramp's added lane.  The Route
 *  has 5 pathways: L1-L4, and pathway 4, which is the short merge lane of the Grand
 *  NB, Grand SB and Citrus on-ramps (each ends before the next detector) and, from
 *  the Azusa NB merge to the end, the added lane L5.  Azusa cars only car-follow in
 *  it (as Redwood's ramp cars stay in L5); no lane rule moves a through car into it.
 *
 *  Ramp junctions that share a detector's postmile have no GPS of their own.  They
 *  are placed by distance (ASSUMPTION, not measured): Grand NB on 48 m past the
 *  Grand off-ramp, Grand SB on 100 m past S5, Citrus on 100 m past S7, Azusa NB off
 *  40 m and Azusa NB on 100 m past S9.  Grand off (767704) and Citrus 2 off (767780)
 *  have their own GPS.
 *
 *  Not modelled: Sunflower on/off (716615, 717693; at S1's postmile, before S1 by the
 *  balance), Azusa SB on (716610; joins at or after S10, the last detector), the HOV lane.
 *  Data notes: S2 Bonnie Cove is imputed by PeMS on every lane; S8 lane 2 and Grand
 *  off lane 2 are imputed; S4 and S5 read about 10% low against their neighbours.
 */
object I210WGAConfig:

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // GPS from data/I210W_Glendora_Azusa/station_map.csv
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val sensor1_gps   = (34.117701, -117.847619)    // 717694 Sunflower Ave,  PM 43.389
    private val sensor2_gps   = (34.117587, -117.856255)    // 772954 Bonnie Cove,    PM 42.889 (imputed)
    private val sensor3_gps   = (34.117234, -117.861438)    // 772933 E/O Glendora,   PM 42.589
    private val sensor4_gps   = (34.120655, -117.871352)    // 717688 Grand 2,        PM 41.969
    private val grandOff_gps  = (34.120718, -117.872305)    // 767704 Grand off,      PM 41.915
    private val sensor5_gps   = (34.120839, -117.874498)    // 717686 Grand 1,        PM 41.789
    private val sensor6_gps   = (34.121071, -117.881454)    // 772918 W/O Barranca,   PM 41.389
    private val citrusOff_gps = (34.120997, -117.887684)    // 767780 Citrus 2 off,   PM 41.031
    private val sensor7_gps   = (34.121161, -117.896071)    // 717685 Citrus,         PM 40.549
    private val sensor8_gps   = (34.121215, -117.902335)    // 772902 Pasadena Ave,   PM 40.189
    private val sensor9_gps   = (34.120813, -117.907180)    // 717682 Azusa 2,        PM 39.909
    private val sensor10_gps  = (34.120999, -117.908877)    // 717678 Azusa 1,        PM 39.809 (5 lanes)

    /** Metres between two GPS points (ScalaTion `LatLong`, great-circle). */
    def metres (p: (Double, Double), q: (Double, Double)): Double =
        new LatLong (p).distance (new LatLong (q))

    /** The point `d` metres from p towards q, along the straight line between them. */
    private def along (p: (Double, Double), q: (Double, Double), d: Double): (Double, Double) =
        val f = d / metres (p, q)
        (p._1 + f * (q._1 - p._1), p._2 + f * (q._2 - p._2))
    end along

    private val WARMUP_M      = 750.0                                          // warm-up length, as Pasadena
    private val warmup_gps    = along (sensor1_gps, sensor2_gps, -WARMUP_M)     // upstream of S1
    private val grandNBOn_gps = along (grandOff_gps, sensor5_gps, 48.0)         // Grand NB on: 48 m past Grand off
    private val grandSBOn_gps = along (sensor5_gps, sensor6_gps, 100.0)         // Grand SB on: 100 m past S5
    private val citrusOn_gps  = along (sensor7_gps, sensor8_gps, 100.0)         // Citrus on:   100 m past S7
    private val azusaOff_gps  = along (sensor9_gps, sensor10_gps, 40.0)         // Azusa NB off: 40 m past S9
    private val azusaOn_gps   = along (sensor9_gps, sensor10_gps, 100.0)        // Azusa NB on: 100 m past S9

    /** The ramp and sensor points above, in driving order, and their junction names. */
    private val baseGPS   = Array (warmup_gps, sensor1_gps, sensor2_gps, sensor3_gps, sensor4_gps,
                                   grandOff_gps, grandNBOn_gps, sensor5_gps, grandSBOn_gps, sensor6_gps,
                                   citrusOff_gps, sensor7_gps, citrusOn_gps, sensor8_gps, sensor9_gps,
                                   azusaOff_gps, azusaOn_gps, sensor10_gps)
    private val baseNames = Array ("warm_up", "sensor1", "sensor2", "sensor3", "sensor4",
                                   "offR_diverge1", "onR_merge1", "sensor5", "onR_merge2", "sensor6",
                                   "offR_diverge2", "sensor7", "onR_merge3", "sensor8", "sensor9",
                                   "offR_diverge3", "onR_merge4", "sensor10")

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Lane-change junctions, merge lanes and the added lane.  Cars change lane only
    // at junctions, so non-counting junctions are added between the counting ones.
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    /** On-ramp (network.ramps On order) whose lane continues to the end: Azusa NB, lane 5 at S10. */
    val ADDED_RAMP = 3

    /** Merge-lane length (m) of the other on-ramps, network.ramps On order.  ASSUMPTION:
     *  not measured.  Grand NB is 100 m so its lane ends about 55 m before S5.
     */
    val AUX_M    = Array (100.0, 200.0, 200.0)
    val AUX_STEP = 50.0                                     // a lane-change junction every 50 m along a merge lane
    require (AUX_M.forall (m => (m / AUX_STEP).isWhole), "merge-lane lengths must be multiples of AUX_STEP")

    /** Lane-change junctions outside the merge lanes: one every LC_STEP metres of a base
     *  segment, at least LC_CLEAR from its ends and from a merge-lane junction.
     *  ASSUMPTION: Pasadena's longest gap used 150 m; applied here to every gap.
     */
    val LC_STEP  = 150.0
    val LC_CLEAR = 20.0

    /** Base junctions where an on-ramp merges (6, 8, 12, 16), network.ramps On order. */
    private val mergeBase = baseNames.indices.filter (b => baseNames(b).startsWith ("onR_merge")).toArray

    /** Every junction in driving order: (GPS, name, base segment it lies on). */
    private val juncList: Array [((Double, Double), String, Int)] =
        val out = ArrayBuffer [((Double, Double), String, Int)] ()
        for b <- baseGPS.indices do
            out += ((baseGPS(b), baseNames(b), b))
            if b < baseGPS.length - 1 then
                val len = metres (baseGPS(b), baseGPS(b + 1))
                val r   = mergeBase.indexOf (b)                                   // on-ramp merging here, -1 if none
                val aux = if r < 0 || r >= AUX_M.length then Seq.empty [Double]
                          else (1 to (AUX_M(r) / AUX_STEP).round.toInt).map (_ * AUX_STEP)
                val lc  = if b == 0 then Seq.empty [Double]                       // warm-up: no lane changes
                          else (1 to (len / LC_STEP).toInt).map (_ * LC_STEP)
                                   .filter (d => aux.forall (a => math.abs (d - a) >= LC_CLEAR))
                val pts = (aux ++ lc).distinct.sorted.filter (d => d >= LC_CLEAR && d <= len - LC_CLEAR)
                for d <- pts do
                    val name = if r >= 0 && r < AUX_M.length && d == AUX_M(r) then s"laneEnd${r + 1}"
                               else s"lc_${b}_${d.toInt}"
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
    private val onRampGPS  = Array (grandNBOn_gps, grandSBOn_gps, citrusOn_gps, azusaOn_gps)   // network.ramps On order
    private val offRampGPS = Array (grandOff_gps, citrusOff_gps, azusaOff_gps)                  // network.ramps Off order

    /** Real length of each segment in metres (segment s runs from junction s to s + 1). */
    val segmentLengthsM: VectorD =
        val n = mainlineGPS.length - 1
        new VectorD (n, Array.tabulate (n) { s => metres (mainlineGPS(s), mainlineGPS(s + 1)) })

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Topology
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    val network: NetworkConfig = NetworkConfig (
        mainline = MainlineSpec (
            id = "I-210-W-Glendora-Azusa",
            segments = juncNames.length - 1,
            lanesPerSegment = 4,
            segmentLengths = Some (segmentLengthsM)
        ),
        ramps = List (
            RampSpec ("onramp1",  joinSegment = baseJunc(6),  mode = RampMode.On),    // 716614 Grand NB on
            RampSpec ("onramp2",  joinSegment = baseJunc(8),  mode = RampMode.On),    // 716613 Grand SB on
            RampSpec ("onramp3",  joinSegment = baseJunc(12), mode = RampMode.On),    // 716612 Citrus on
            RampSpec ("onramp4",  joinSegment = baseJunc(16), mode = RampMode.On),    // 716611 Azusa NB on (adds L5)
            RampSpec ("offramp1", joinSegment = baseJunc(5),  mode = RampMode.Off),   // 767704 Grand off
            RampSpec ("offramp2", joinSegment = baseJunc(10), mode = RampMode.Off),   // 767780 Citrus 2 off
            RampSpec ("offramp3", joinSegment = baseJunc(15), mode = RampMode.Off)    // 717681 Azusa NB off
        ),
        sensors = List (
            SensorSpec ("sensor1",  segment = baseJunc(1)),     // 717694
            SensorSpec ("sensor2",  segment = baseJunc(2)),     // 772954 (imputed)
            SensorSpec ("sensor3",  segment = baseJunc(3)),     // 772933
            SensorSpec ("sensor4",  segment = baseJunc(4)),     // 717688
            SensorSpec ("sensor5",  segment = baseJunc(7)),     // 717686
            SensorSpec ("sensor6",  segment = baseJunc(9)),     // 772918
            SensorSpec ("sensor7",  segment = baseJunc(11)),    // 717685
            SensorSpec ("sensor8",  segment = baseJunc(13)),    // 772902
            SensorSpec ("sensor9",  segment = baseJunc(14)),    // 717682
            SensorSpec ("sensor10", segment = baseJunc(17))     // 717678 (5 lanes)
        )
    )

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Lanes as segment indices (derived from the junction list)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    val ROUTE_LANES = network.mainline.lanesPerSegment + 1  // the 4 PeMS lanes plus pathway 4
    val AUX_LANE    = ROUTE_LANES - 1                        // pathway 4: merge lanes upstream, added lane L5 at the end

    /** The detector that counts 5 lanes (lane 5 = the added lane). */
    val LANE5_SENSOR = "sensor10"

    /** Drawing position of each lane, in lane spacings: pathway 4 is drawn as a full lane outside L4. */
    val DRAWN_SLOT: Array [Double] = Array.tabulate (ROUTE_LANES) (_.toDouble)

    // Spread and safety settings.  ASSUMPTION: Pasadena's starting values, not calibrated here.
    val SPREAD_DK     = 5.0                                  // veh/km density difference that moves a car inward
    val SPREAD_WINDOW = 200.0                                // m of lane ahead compared
    val ZONE_UP_M     = 400.0                                // a merge influence area starts this far before the merge
    val ZONE_DOWN_M   = 550.0                                // and ends this far past it (or at the next sensor, if sooner)
    val B_SAFE        = 4.0                                  // m/s^2 braking nobody may exceed because of a lane change

    private val mergeJunc   = mergeBase.map (baseJunc (_))                         // On order
    private val laneEndJunc = AUX_M.indices.map (r => juncNames.indexOf (s"laneEnd${r + 1}")).toArray
    private val juncPos     = Array.tabulate (juncNames.length) (j => (0 until j).map (segmentLengthsM(_)).sum)
    private def nextSensor (j: Int): Int = (j + 1 until juncNames.length).find (juncNames(_).startsWith ("sensor")).get

    for r <- AUX_M.indices do
        require (laneEndJunc(r) > mergeJunc(r) && laneEndJunc(r) < nextSensor (mergeJunc(r)),
                 s"merge lane ${r + 1} must end after its merge and before the next counting sensor")
    require (mergeJunc.length == AUX_M.length + 1 && ADDED_RAMP == AUX_M.length,
             "every on-ramp but the last has a merge lane; the last adds L5")

    /** Segments of the added lane L5: from the Azusa NB merge to the end of the corridor. */
    val addedSegs: Set [Int] = (mergeJunc(ADDED_RAMP) until juncNames.length - 1).toSet

    /** Segments on which pathway 4 exists: each merge lane, plus the added lane. */
    val auxSegs: Set [Int] = AUX_M.indices.flatMap (r => mergeJunc(r) until laneEndJunc(r)).toSet ++ addedSegs

    /** Segments that start inside a merge influence area: from ZONE_UP_M before a merge to
     *  ZONE_DOWN_M past it, never beyond the next sensor.  Only merges whose lane ends: the
     *  Azusa NB cars stay in L5, so that merge has no influence area.
     */
    val zoneSegs: Set [Int] = AUX_M.indices.flatMap { r =>
        val m = mergeJunc(r)
        (0 until nextSensor (m)).filter (s => juncPos(s) >= juncPos(m) - ZONE_UP_M &&
                                              juncPos(s) <  juncPos(m) + ZONE_DOWN_M) }.toSet

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Time and data: 15-minute bins, 06:00-17:45 (48 rows, as Pasadena), one folder per day.
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    val BIN_SECONDS = 900.0
    val N_BINS      = 48
    val window: TimeWindow = TimeWindow (startRow = 0, endRow = N_BINS, binSeconds = BIN_SECONDS)

    /** Columns: time, total, avg, then flow/speed pairs per lane (col 3 = L1 flow). */
    val layout: ColumnLayout = ColumnLayout (VectorI (3, 5, 7, 9), VectorI (4, 6, 8, 10), 0.44704)   // 4 lanes, mph -> m/s
    val layoutS10: ColumnLayout = PeMSDataLoader.I210_MainlineLayout                               // 5 lanes (S10 only)

    val DAYS = Array ("2024-12-03")
    val DEFAULT_DAY = "2024-12-03"

    def mainlineDir (day: String): String = s"I210W_Glendora_Azusa/Mainline_VDS_I210W_Glendora_Azusa_15min/$day"
    def rampDir (day: String): String     = s"I210W_Glendora_Azusa/Ramps_VDS_I210W_Glendora_Azusa_15min/$day"

    val mainlineFiles = List ("1-717694ML.csv", "2-772954ML.csv", "3-772933ML.csv", "4-717688ML.csv", "5-717686ML.csv",
                              "6-772918ML.csv", "7-717685ML.csv", "8-772902ML.csv", "9-717682ML.csv", "10-717678ML.csv")
    val onRampFiles   = List ("4-716614OR.csv", "5-716613OR.csv", "7-716612OR.csv", "9-716611OR.csv")   // network.ramps On order
    val offRampFiles  = List ("4-767704FR.csv", "6-767780FR.csv", "9-717681FR.csv")                     // network.ramps Off order

    /** Demand: mainline anchor S1 per lane, plus the four on-ramps.  Off-ramps are not sources.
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
    /** Exit fraction per 15-min row for cars in the outer lane (L4) at each off-ramp,
     *  p_r(k) = FR_r(k) / S_up_L4(k), with S_up the last detector upstream of the
     *  diverge: S4 for Grand, S6 for Citrus 2, S9 for Azusa NB.  Capped at 1.
     *  @param dem  the demand (day folder, window and layout)
     *  @return one VectorD per off-ramp, in network.ramps Off order
     */
    def exitFractions (dem: PeMSDemand): Array [VectorD] =
        val outer    = network.mainline.lanesPerSegment - 1                    // L4 (lane 0 = median side)
        val upstream = Array (3, 5, 8)                                          // sensor index per off-ramp
        Array.tabulate (offRampFiles.length) { r =>
            val fr = PeMSDataLoader.loadRampSensor (s"${rampDir (dem.dataDir.split ('/').last)}/${offRampFiles(r)}",
                                                     dem.window)(?, 0)
            val up = PeMSDataHelper.loadMainlineSensor (dem, upstream(r), dem.window, dem.layout)._1(?, outer)
            new VectorD (up.dim, Array.tabulate (up.dim) { k =>
                if up(k) > 0.0 then math.min (fr(k) / up(k), 1.0) else 0.0 })
        }
    end exitFractions

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    // Screen coordinates (as I210WConfig, for 4 on- and 3 off-ramps)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::

    private val LANE_GAP = 50.0                         // Route's default laneGap

    /** Animation canvas (pixels): about 2.3 px per metre of road, as Pasadena.  Drawing only. */
    val CANVAS: (Int, Int) = (15000, 7000)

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

    /** On-ramp end points: on pathway 4 at each merge junction. */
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

    /** Off-ramp r start point: on the outer lane L4 at its diverge junction. */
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

end I210WGAConfig


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Print the corridor's junction order, real segment lengths and total length.
 *  > runMain scalation.simulation.process.model.i210wga.i210wgaConfigTest
 */
@main def i210wgaConfigTest (): Unit =
    val names = I210WGAConfig.juncNames
    val L = I210WGAConfig.segmentLengthsM
    println ("I-210 W Glendora-Azusa: segment lengths (m)")
    for s <- 0 until L.dim do
        val tag = (if I210WGAConfig.addedSegs.contains (s) then " added lane L5"
                   else if I210WGAConfig.auxSegs.contains (s) then " merge lane" else "") +
                  (if I210WGAConfig.zoneSegs.contains (s) then " spread" else "")
        println (f"  seg $s%2d  ${names(s)}%-14s -> ${names(s + 1)}%-14s ${L(s)}%7.1f m$tag")
    val s1s10 = L(1 until L.dim).sum                                             // sensor1 to sensor10, without the warm-up
    println (f"  total ${L.sum}%.0f m, sensor1 to sensor10 $s1s10%.0f m (${s1s10 / 1609.344}%.2f mi)")
end i210wgaConfigTest
