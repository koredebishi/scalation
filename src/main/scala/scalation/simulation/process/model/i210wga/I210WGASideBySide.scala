//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Mon Dec 28 2026
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    I-210 W Glendora-Azusa side-by-side plots: PeMS vs Micro vs Meso vs Mixed.
 *           Cloned from i210w/I210WSideBySide for 10 stations: sensor1-9 have 4 lanes
 *           (from the run's validation_data.csv), sensor10 has 5 (from the run's
 *           sensor10_data.csv, I210WGAEval).  Paste each run's prefix after its eval;
 *           a model with no run yet (prefix "") is left out of the plots.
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

    val nLanes   = 4                                            // lanes of sensor1-9
    val nSensors = 9                                            // sensors in validation_data.csv
    val s10      = 10                                           // the 5-lane sensor (own file)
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

    // PeMS columns: time, total, avg speed, then (flow, speed) per lane
    val pemsFlow4  = VectorI (3, 5, 7, 9)
    val pemsSpeed4 = VectorI (4, 6, 8, 10)
    val pemsFlow5  = VectorI (3, 5, 7, 9, 11)
    val pemsSpeed5 = VectorI (4, 6, 8, 10, 12)

    /** Sim CSV lane-flow columns for sensor s (1..9): S1 = 0-3, S2 = 4-7, ... */
    def simFlowCols (s: Int): Range = (s - 1) * nLanes until s * nLanes

    /** Sim CSV lane-speed columns for sensor s (1..9): speeds start after all flows (col 36). */
    def simSpeedCols (s: Int): Range = nSensors * nLanes + (s - 1) * nLanes until nSensors * nLanes + s * nLanes

    /** Number of lanes at sensor s. */
    def lanesAt (s: Int): Int = if s == s10 then nLanes + 1 else nLanes

    /** PeMS lane flow (veh / 15 min) and speed (m/s) of sensor s (1..10). */
    def pemsLanes (s: Int): (MatrixD, MatrixD) =
        val raw        = MatrixD.load (pemsDir + pemsFiles(s - 1))
        val (fc, vc)   = if s == s10 then (pemsFlow5, pemsSpeed5) else (pemsFlow4, pemsSpeed4)
        (raw(?, fc), raw(?, vc) * 0.44704)                      // mph -> m/s (sim is m/s)
    end pemsLanes

    /** Simulated lane flow and speed of sensor s (1..10) in run `run`. */
    def simLanes (run: String, s: Int): (MatrixD, MatrixD) =
        if s == s10 then
            val m  = MatrixD.load (runDir + run + "_sensor10_data.csv", skip = 1)   // L1-L5 flow, then L1-L5 speed
            val nl = lanesAt (s)
            (m(?, 0 until nl), m(?, nl until 2 * nl))
        else
            val m = MatrixD.load (runDir + run + "_validation_data.csv", skip = 1)  // skip the header row
            (m(?, simFlowCols (s)), m(?, simSpeedCols (s)))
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
    val sensors = 1 to s10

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
    val sensors = 1 to s10

    val pemsProf = VectorD (sensors.map (s => pemsLanes (s)._2.mean(lane)))
    val simProf  = runs.map ((_, run) => VectorD (sensors.map (s => simLanes (run, s)._2.mean(lane))))
    val x        = VectorD (sensors.map (_.toDouble))           // sensor number along the corridor
    val zero     = new VectorD (x.dim)                          // baseline so the y-axis starts at 0
    val names    = ("PeMS" +: runs.map (_._1)).toArray

    new PlotM (x, MatrixD ((pemsProf +: simProf) :+ zero), names,
               s"I-210 W GA Lane ${lane + 1}: Mean Speed by Sensor (m/s)", lines = true)

end i210wgaSpeedProfile
