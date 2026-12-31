//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Mon Dec 28 2026
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    I-210 W Glendora-Azusa side-by-side plots: PeMS vs Micro vs Meso vs Mixed.
 *           Cloned from i210w/I210WSideBySide for 10 stations: sensor1-9 have 4 lanes,
 *           sensor10 has 5, all read from the run's validation_data.csv by column name.
 *           Paste each run's prefix after its eval; a model with no run yet (prefix "")
 *           is left out of the plots.
 */

package scalation
package simulation
package process
package model
package i210wga

import scalation.mathstat.*

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Files and column layout shared by the Glendora-Azusa plots.
 *  Paste the run prefix after each eval, e.g. "micro/run_1798..._abcd" (the part of
 *  log/simulation/i210wga/micro/run_<id>_validation_data.csv before "_validation_data.csv").
 */
object I210WGARuns:

    val nSensors = 10                                           // sensors in validation_data.csv
    val binMin   = 15.0                                         // minutes per PeMS row

    // Paths are relative to DATA_DIR (data/)
    val pemsFiles = I210WGAConfig.mainlineFiles.toArray         // S1..S10
    val pemsDir   = "I210W_Glendora_Azusa/Mainline_VDS_I210W_Glendora_Azusa_15min/2024-12-03/"

    val runDir    = "../log/simulation/i210wga/"                // runs land in {micro, mixed, meso}
    val micro_run = "micro/run_1798618946044_4ea98492-c0c1-4bca-b154-696985b5f925"   // evalI210WGA
    val meso_run  = ""                                          // evalI210WGAFullMeso
    val mixed_run = ""                                          // (no mixed model yet)

    /** The models that have a run, with their labels. */
    val runs: IndexedSeq [(String, String)] =
        IndexedSeq (("Micro", micro_run), ("Meso", meso_run), ("Mixed", mixed_run)).filter (_._2.nonEmpty)

    require (runs.nonEmpty, "set at least one run prefix")

    /** Header (column names) of the first run's validation_data.csv, read once. */
    private val firstHeader: Array [String] = MatrixD.loadH (runDir + runs.head._2 + "_validation_data.csv")._2

    /** Number of lanes at sensor s (1..10), from the first run's header. */
    def lanesAt (s: Int): Int = firstHeader.count (h => h.startsWith (s"S${s}L") && h.endsWith ("_Flow"))

    /** The columns of one run CSV for sensor s (1..10) and `kind` ("Flow" or "Speed"),
     *  found by header name, lanes 1 .. lanesAt (s).
     *  @param header  the run CSV's header (from `MatrixD.loadH`)
     *  @param s       the sensor (1..10)
     *  @param kind    "Flow" or "Speed"
     */
    def simCols (header: Array [String], s: Int, kind: String): Array [Int] =
        Array.tabulate (lanesAt (s)) { l =>
            val name = s"S${s}L${l + 1}_$kind"
            val col  = header.indexOf (name)
            require (col >= 0, s"no column $name in the run CSV")
            col }
    end simCols

    /** PeMS lane flow (veh / 15 min) and speed (m/s) of sensor s (1..10).
     *  PeMS columns: time, total, avg speed, then (flow, speed) per lane.
     */
    def pemsLanes (s: Int): (MatrixD, MatrixD) =
        val raw   = MatrixD.load (pemsDir + pemsFiles(s - 1))
        val lanes = 0 until lanesAt (s)
        val fc    = VectorI (lanes.map (l => 3 + 2 * l))
        val vc    = VectorI (lanes.map (l => 4 + 2 * l))
        (raw(?, fc), raw(?, vc) * 0.44704)                      // mph -> m/s (sim is m/s)
    end pemsLanes

    /** Simulated lane flow and speed of sensor s (1..10) in run `run`. */
    def simLanes (run: String, s: Int): (MatrixD, MatrixD) =
        val (m, header) = MatrixD.loadH (runDir + run + "_validation_data.csv")
        (m(?, simCols (header, s, "Flow")), m(?, simCols (header, s, "Speed")))
    end simLanes

end I210WGARuns

import I210WGARuns.*

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Flow for one sensor (1..10): one plot per lane, PeMS vs the models with a run.
 *  > runMain scalation.simulation.process.model.i210wga.i210wgaFlowBySensor
 */
@main def i210wgaFlowBySensor (): Unit =

    val sensor = 7                                             // which detector to plot: 1 .. 10

    val pemsFlow = pemsLanes (sensor)._1
    val simFlow  = runs.map ((_, run) => simLanes (run, sensor)._1)
    val time     = VectorD.range (0, pemsFlow.dim) * binMin     // minutes after 6:00, one point per 15-min bin
    val zero     = new VectorD (time.dim)                       // baseline so the y-axis starts at 0
    val names    = ("PeMS" +: runs.map (_._1)).toArray

    for lane <- 0 until lanesAt (sensor) do
        val series = (pemsFlow(?, lane) +: simFlow.map (_(?, lane))) :+ zero
        new PlotM (time, MatrixD (series), names,
                   s"I-210 W GA Sensor $sensor Lane ${lane + 1}: Flow Over Time (veh / 15 min)", lines = true)

end i210wgaFlowBySensor


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Speed for one sensor (1..10): one plot per lane, all in m/s.
 *  > runMain scalation.simulation.process.model.i210wga.i210wgaSpeedBySensor
 */
@main def i210wgaSpeedBySensor (): Unit =

    val sensor = 10                                             // which detector to plot: 1 .. 10

    val pemsSpeed = pemsLanes (sensor)._2
    val simSpeed  = runs.map ((_, run) => simLanes (run, sensor)._2)
    val time      = VectorD.range (0, pemsSpeed.dim) * binMin   // minutes after 6:00, one point per 15-min bin
    val zero      = new VectorD (time.dim)                      // baseline so the y-axis starts at 0
    val names     = ("PeMS" +: runs.map (_._1)).toArray

    for lane <- 0 until lanesAt (sensor) do
        val series = (pemsSpeed(?, lane) +: simSpeed.map (_(?, lane))) :+ zero
        new PlotM (time, MatrixD (series), names,
                   s"I-210 W GA Sensor $sensor Lane ${lane + 1}: Speed Over Time (m/s)", lines = true)

end i210wgaSpeedBySensor


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Mean flow by sensor for one lane (1-4, present at every sensor): one point per
 *  sensor, S1..S10 (veh per 15 min).
 *  > runMain scalation.simulation.process.model.i210wga.i210wgaFlowProfile
 */
@main def i210wgaFlowProfile (): Unit =

    val lane    = 3                                             // 0..3: which lane (3 = lane 4, the outer lane)
    val sensors = 1 to nSensors

    val pemsProf = VectorD (sensors.map (s => pemsLanes (s)._1.mean(lane)))        // column means, then pick the lane
    val simProf  = runs.map ((_, run) => VectorD (sensors.map (s => simLanes (run, s)._1.mean(lane))))
    val x        = VectorD (sensors.map (_.toDouble))           // sensor number along the corridor
    val zero     = new VectorD (x.dim)                          // baseline so the y-axis starts at 0
    val names    = ("PeMS" +: runs.map (_._1)).toArray

    new PlotM (x, MatrixD ((pemsProf +: simProf) :+ zero), names,
               s"I-210 W GA Lane ${lane + 1}: Mean Flow by Sensor (veh / 15 min)", lines = true)

end i210wgaFlowProfile


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Mean speed by sensor for one lane (1-4, present at every sensor): one point per
 *  sensor, S1..S10 (m/s).
 *  > runMain scalation.simulation.process.model.i210wga.i210wgaSpeedProfile
 */
@main def i210wgaSpeedProfile (): Unit =

    val lane    = 3                                             // 0..3: which lane (3 = lane 4, the outer lane)
    val sensors = 1 to nSensors

    val pemsProf = VectorD (sensors.map (s => pemsLanes (s)._2.mean(lane)))
    val simProf  = runs.map ((_, run) => VectorD (sensors.map (s => simLanes (run, s)._2.mean(lane))))
    val x        = VectorD (sensors.map (_.toDouble))           // sensor number along the corridor
    val zero     = new VectorD (x.dim)                          // baseline so the y-axis starts at 0
    val names    = ("PeMS" +: runs.map (_._1)).toArray

    new PlotM (x, MatrixD ((pemsProf +: simProf) :+ zero), names,
               s"I-210 W GA Lane ${lane + 1}: Mean Speed by Sensor (m/s)", lines = true)

end i210wgaSpeedProfile
