//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Sun Oct 25 2026
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    Redwood Creek side-by-side plots: PeMS vs Micro vs Meso vs Mixed.
 *           Copied from calroute101/SideBySideTable and modified for 5 lanes,
 *           the Redwood PeMS files/columns and the sim CSV offsets.
 */

package scalation
package simulation
package process
package model
package redwood101

import scalation.mathstat.*

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Files and column layout shared by the Redwood plots.
 *  Paste the three run files after `evalRedwood`, `evalRedwoodWithMeso`, `evalRedwoodFullMeso`.
 *  Sim columns are found by their header name (S<s>L<l>_Flow / _Speed), so a sensor
 *  may have fewer lanes than another (sensor3 has 4).
 */
object RedwoodRuns:

    val nSensors = 5

    // Paths are relative to DATA_DIR (data/)
    val pemsFiles = Array ("1-404531ML.csv", "2-404532ML.csv", "3-401834ML.csv",
                           "4-401833ML.csv", "5-401929ML.csv")                 // sensor 1..5 (Redwood Creek)
    val pemsDir   = "US101N_Redwood/Mainline_VDS_US101N_Redwood_15min/2019-02-12/"

    val micro_file = "../log/simulation/redwood/micro/run_1798661692530_1a54bcaf-60c9-48af-a419-8d917f354874_validation_data.csv"   // RedwoodCreek101
    val meso_file  = "../log/simulation/redwood/meso/run_1796616383449_14f871b6-25e0-4344-884c-9681e457d7b1_validation_data.csv"    // RedwoodCreek101_fullMeso (old corridor)
    val mixed_file = "../log/simulation/redwood/mixed/run_1796616455494_fdeb7aad-8052-432e-8bdd-62252bab6fce_validation_data.csv"   // RedwoodCreek101_withMeso (old corridor)

    /** The micro run's header, read once: it gives each sensor's lanes. */
    private val microHeader: Array [String] = MatrixD.loadH (micro_file)._2

    /** Number of lanes of sensor s (1..5), from the micro run's header. */
    def lanesOf (s: Int): Int = microHeader.count (h => h.startsWith (s"S${s}L") && h.endsWith ("_Flow"))

    /** PeMS columns of sensor s: time, total, avg speed, then (flow, speed) per lane. */
    def pemsFlowCols (s: Int): VectorI  = VectorI ((0 until lanesOf (s)).map (l => 3 + 2 * l))
    def pemsSpeedCols (s: Int): VectorI = VectorI ((0 until lanesOf (s)).map (l => 4 + 2 * l))

    /** The columns of one run CSV for sensor s (1..5) and `kind` ("Flow" or "Speed"),
     *  found by header name, lanes 1 .. lanesOf (s).
     *  @param header  the run CSV's header (from `MatrixD.loadH`)
     *  @param s       the sensor (1..5)
     *  @param kind    "Flow" or "Speed"
     */
    def simCols (header: Array [String], s: Int, kind: String): Array [Int] =
        Array.tabulate (lanesOf (s)) { l =>
            val name = s"S${s}L${l + 1}_$kind"
            val col  = header.indexOf (name)
            require (col >= 0, s"no column $name in the run CSV")
            col }
    end simCols

end RedwoodRuns

import RedwoodRuns.*

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Flow for one sensor (1..5): one plot per lane, PeMS vs Micro vs Meso vs Mixed.
 *  > runMain scalation.simulation.process.model.redwood101.redwoodFlowBySensor
 */
@main def redwoodFlowBySensor (): Unit =

    val sensor = 5                                              // which detector to plot: 1 .. 5

    val readPems            = MatrixD.load (pemsDir + pemsFiles(sensor - 1))
    val (readMicro, hMicro) = MatrixD.loadH (micro_file)        // header row -> column names
    val (readMeso,  hMeso)  = MatrixD.loadH (meso_file)
    val (readMixed, hMixed) = MatrixD.loadH (mixed_file)

    val pemsFlow  = readPems(?, pemsFlowCols (sensor))
    val microFlow = readMicro(?, simCols (hMicro, sensor, "Flow"))
    val mesoFlow  = readMeso(?, simCols (hMeso, sensor, "Flow"))
    val mixedFlow = readMixed(?, simCols (hMixed, sensor, "Flow"))

    val time = VectorD.range (0, pemsFlow.dim) * 15.0           // minutes after 6:00, one point per 15-min bin
    val zero = new VectorD (time.dim)                           // baseline so the y-axis starts at 0

    for lane <- 0 until lanesOf (sensor) do
        new PlotM (time, MatrixD (pemsFlow(?, lane), microFlow(?, lane), mesoFlow(?, lane), mixedFlow(?, lane), zero),
                   Array ("PeMS", "Micro", "Meso", "Mixed"),
                   s"Redwood Sensor $sensor Lane ${lane + 1}: Flow Over Time", lines = true)

end redwoodFlowBySensor


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Speed for one sensor (1..5): one plot per lane, all in m/s.
 *  > runMain scalation.simulation.process.model.redwood101.redwoodSpeedBySensor
 */
@main def redwoodSpeedBySensor (): Unit =

    val sensor = 4                                              // which detector to plot: 1 .. 5

    val readPems            = MatrixD.load (pemsDir + pemsFiles(sensor - 1))
    val (readMicro, hMicro) = MatrixD.loadH (micro_file)
    val (readMeso,  hMeso)  = MatrixD.loadH (meso_file)
    val (readMixed, hMixed) = MatrixD.loadH (mixed_file)

    val pemsSpeed  = readPems(?, pemsSpeedCols (sensor)) * 0.44704   // PeMS lane speeds, mph -> m/s (sim is m/s)
    val microSpeed = readMicro(?, simCols (hMicro, sensor, "Speed"))
    val mesoSpeed  = readMeso(?, simCols (hMeso, sensor, "Speed"))
    val mixedSpeed = readMixed(?, simCols (hMixed, sensor, "Speed"))

    val time = VectorD.range (0, pemsSpeed.dim) * 15.0          // minutes after 6:00, one point per 15-min bin
    val zero = new VectorD (time.dim)                           // baseline so the y-axis starts at 0

//    for lane <- 0 until lanesOf (sensor) do
//        new PlotM (time, MatrixD (pemsSpeed(?, lane), microSpeed(?, lane), mesoSpeed(?, lane), mixedSpeed(?, lane), zero),
//                   Array ("PeMS", "Micro", "Meso", "Mixed"),
//                   s"Redwood Sensor $sensor Lane ${lane + 1}: Speed Over Time (m/s)", lines = true)
    for lane <- 0 until lanesOf (sensor) do
        new PlotM (time, MatrixD (pemsSpeed(?, lane), microSpeed(?, lane), mesoSpeed(?, lane), zero),
            Array ("PeMS", "Micro", "Meso"),
            s"Redwood Sensor $sensor Lane ${lane + 1}: Speed Over Time (m/s)", lines = true)

end redwoodSpeedBySensor


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Mean flow by sensor for one lane: one point per sensor that has the lane (veh per 15 min).
 *  > runMain scalation.simulation.process.model.redwood101.redwoodFlowProfile
 */
@main def redwoodFlowProfile (): Unit =

    val lane = 4                                                // 0..4: which lane (4 = lane 5, the ramp lane)

    val sensors             = (1 to nSensors).filter (s => lane < lanesOf (s))   // sensor3 has no lane 5
    val (micro_Mat, hMicro) = MatrixD.loadH (micro_file)
    val (meso_Mat,  hMeso)  = MatrixD.loadH (meso_file)
    val (mixed_Mat, hMixed) = MatrixD.loadH (mixed_file)

    // Column means, then pick the lane
    val pems_prof  = VectorD (sensors.map (s => MatrixD.load (pemsDir + pemsFiles(s - 1))(?, pemsFlowCols (s)).mean(lane)))
    val micro_prof = VectorD (sensors.map (s => micro_Mat(?, simCols (hMicro, s, "Flow")).mean(lane)))
    val meso_prof  = VectorD (sensors.map (s => meso_Mat(?, simCols (hMeso, s, "Flow")).mean(lane)))
    val mixed_prof = VectorD (sensors.map (s => mixed_Mat(?, simCols (hMixed, s, "Flow")).mean(lane)))

    val x    = VectorD (sensors.map (_.toDouble))                // sensor number along the corridor
    val zero = new VectorD (x.dim)                               // baseline so the y-axis starts at 0
    new PlotM (x, MatrixD (pems_prof, micro_prof, meso_prof, mixed_prof, zero),
               Array ("PeMS", "Micro", "Meso", "Mixed"), s"Redwood Lane ${lane + 1}: Mean Flow by Sensor (veh/15 min)", lines = true)

end redwoodFlowProfile


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Mean speed by sensor for one lane: one point per sensor that has the lane (m/s).
 *  > runMain scalation.simulation.process.model.redwood101.redwoodSpeedProfile
 */
@main def redwoodSpeedProfile (): Unit =

    val lane = 1                                                // 0..4: which lane (1 = lane 2)

    val sensors             = (1 to nSensors).filter (s => lane < lanesOf (s))   // sensor3 has no lane 5
    val (micro_Mat, hMicro) = MatrixD.loadH (micro_file)
    val (meso_Mat,  hMeso)  = MatrixD.loadH (meso_file)
    val (mixed_Mat, hMixed) = MatrixD.loadH (mixed_file)

    // Column means, then pick the lane; PeMS mph -> m/s
    val pems_prof  = VectorD (sensors.map (s => (MatrixD.load (pemsDir + pemsFiles(s - 1))(?, pemsSpeedCols (s)) * 0.44704).mean(lane)))
    val micro_prof = VectorD (sensors.map (s => micro_Mat(?, simCols (hMicro, s, "Speed")).mean(lane)))
    val meso_prof  = VectorD (sensors.map (s => meso_Mat(?, simCols (hMeso, s, "Speed")).mean(lane)))
    val mixed_prof = VectorD (sensors.map (s => mixed_Mat(?, simCols (hMixed, s, "Speed")).mean(lane)))

    val x    = VectorD (sensors.map (_.toDouble))                // sensor number along the corridor
    val zero = new VectorD (x.dim)                               // baseline so the y-axis starts at 0
    new PlotM (x, MatrixD (pems_prof, micro_prof, meso_prof, mixed_prof, zero),
               Array ("PeMS", "Micro", "Meso", "Mixed"), s"Redwood Lane ${lane + 1}: Mean Speed by Sensor (m/s)", lines = true)

end redwoodSpeedProfile
