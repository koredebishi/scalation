//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** @author  Bishi
 *  @version 2.0
 *  @date    Mon Dec 28 2026
 *  @see     LICENSE (MIT style license file).
 *
 *  @note    Evaluation runs for the I-210 W Glendora-Azusa micro, mixed and full-meso
 *           models.  Cloned from `I210WEval` (Pasadena): same steps and exports, plus
 *           the sensor10 lane report (5 lanes), which the 4-lane `SimulationReport`
 *           cannot hold.
 */

package scalation
package simulation
package process
package model
package i210wga

import scalation.{banner, cfor, gauge, EasyWriter}
import scalation.mathstat.VectorD
import scalation.simulation.process.config.{DynamicsConfig, PeMSDataLoader}
import scalation.simulation.process.model.calroute101.{CalRouteReadings, SimulationReport}

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Evaluation runs, written to log/simulation/i210wga/{micro, mixed, meso} (the folders must exist).
 *  > runMain scalation.simulation.process.model.i210wga.evalI210WGA
 *  > runMain scalation.simulation.process.model.i210wga.evalI210WGAWithMeso
 *  > runMain scalation.simulation.process.model.i210wga.evalI210WGAFullMeso
 */
@main def evalI210WGA (): Unit =
    evalI210WGARun ("I210WGA", "i210wga/micro", () => new I210WGA (animating = false))

@main def evalI210WGAWithMeso (): Unit =
    evalI210WGARun ("I210WGA_withMeso", "i210wga/mixed", () => new I210WGA_withMeso (animating = false))

@main def evalI210WGAFullMeso (): Unit =
    evalI210WGARun ("I210WGA_fullMeso", "i210wga/meso", () => new I210WGA_fullMeso (animating = false))

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Build, run, report and export one Glendora-Azusa model.  The validation report
 *  covers sensor1-9 (4 lanes); sensor10 (5 lanes) has its own lane report.
 *  @param label      the model name for the banner
 *  @param folder     the existing sub-folder of log/simulation/ to write into
 *  @param makeModel  builds the model (construction is timed as setup)
 */
private def evalI210WGARun (label: String, folder: String, makeModel: () => Model & CalRouteReadings): Unit =
    banner (s"EVALUATION RUN - $label (Unoptimized), day ${I210WGAConfig.DEFAULT_DAY}")

    val dynamicsConfig = DynamicsConfig.idmDefault
    val defaultParams  = dynamicsConfig.cfParams.toVector
    println (s"Applying parameters: $defaultParams")
    Vehicle.setProps (Vehicle.setParams (defaultParams))

    var model: Model & CalRouteReadings = null
    val setupMs = gauge { model = makeModel () }                            // model construction

    println ("Running simulation...")
    val runMs = gauge { model.simulate (); model.waitFinished () }          // simulate + waitFinished

    val wallTime = f"setup ${setupMs / 1000}%.1f s   run ${runMs / 1000}%.1f s   total ${(setupMs + runMs) / 1000}%.1f s"
    println (s"[wall] $wallTime")

    val sensors1to9 = model.getPemsSensorIndices.init                       // the 4-lane sensors
    val report = SimulationReport.fromJunctions (model.getJunctions, sensors1to9, model.getDemandConfig)
    println (s"Fitness value: ${report.fitness ()}")
    report.report ()
    val runPrefix = SimulationReport.exportRun (model, dynamicsConfig.toString, defaultParams, wallTime,
                                                Some (report.validate ()), folder)
    report.exportCSV (s"${runPrefix}_validation_data.csv")
    report.exportReport (s"${runPrefix}_validation_report.txt")
    exportI210WGARamps (model, s"${runPrefix}_ramp_report.txt")
    exportI210WGASensor10 (model, s"${runPrefix}_sensor10_lanes.txt")

    Model.shutdown ()
end evalI210WGARun

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Ramp report of one Glendora-Azusa run, ramps in driving order.  On-ramps count
 *  where the ramp car joins the freeway (onR_merge); off-ramps at the exit
 *  (offR_sensor).  PeMS: the same ramp files the demand and the exit fractions use.
 *  @param model     the completed model
 *  @param filename  the output filename (relative to log/simulation/)
 */
private def exportI210WGARamps (model: Model & CalRouteReadings, filename: String): Unit =
    val dem    = model.getDemandConfig
    val dir    = I210WGAConfig.rampDir (dem.dataDir.split ('/').last)
    val on     = I210WGAConfig.onRampFiles
    val off    = I210WGAConfig.offRampFiles
    val labels = Array ("Grand off", "Grand NB on", "Grand SB on", "Citrus 2 off", "Citrus on", "Azusa NB off", "Azusa NB on")
    val recs   = Array ("offR_sensor1", "onR_merge1", "onR_merge2", "offR_sensor2", "onR_merge3", "offR_sensor3", "onR_merge4")
    val files  = Array (off(0), on(0), on(1), off(1), on(2), off(2), on(3))
    val onRamp = Array (false, true, true, false, true, false, true)
    val pems   = files.map (f => PeMSDataLoader.loadRampSensor (s"$dir/$f", dem.window).col(0))
    SimulationReport.exportRampReport (model, labels, recs, pems, onRamp, filename)
end exportI210WGARamps

//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Lane report of sensor10 (Azusa 1, 5 lanes; L5 = the lane the Azusa NB on-ramp
 *  adds): one row per lane, flow and speed over the 15-min bins, simulated (the
 *  junction's recorder) against PeMS (the same file, 5-lane columns).  Metrics from
 *  `SimulationReport.seriesMetrics`, the same as the lane rows of the main report.
 *  Lane level only: no station row.
 *  @param model     the completed model
 *  @param filename  the output filename (relative to log/simulation/)
 */
private def exportI210WGASensor10 (model: Model & CalRouteReadings, filename: String): Unit =
    val dem          = model.getDemandConfig
    val s10          = model.getJunctions(model.getPemsSensorIndices.last)
    val (simF, simV) = s10.getRecorderMat
    val path         = s"${dem.dataDir}/${I210WGAConfig.mainlineFiles.last}"
    val (obsF, obsV) = PeMSDataLoader.loadMainlineSensor (path, dem.window, I210WGAConfig.layoutS10)
    require (simF.dim == obsF.dim && simF.dim2 == obsF.dim2, s"${s10.name}: sim ${simF.dim}x${simF.dim2} vs PeMS ${obsF.dim}x${obsF.dim2}")

    val writer = new EasyWriter ("simulation", filename)
    try
        val w = 150
        writer.println ("=" * w)
        writer.println (s"LANE-LEVEL VALIDATION, ${s10.name} (5 lanes; L5 = added lane of the Azusa NB on-ramp)")
        writer.println ("=" * w)
        writer.println (f"${"Lane"}%-6s ${"PeMS Total"}%-11s ${"Sim Total"}%-11s ${"Flow R²"}%-10s ${"Flow NRMSE*100"}%-15s ${"Flow NMAE*100"}%-14s ${"PeMS Speed"}%-11s ${"Sim Speed"}%-11s ${"Speed R²"}%-10s ${"Speed NRMSE*100"}%-16s ${"Speed NMAE*100"}%-15s")
        writer.println ("-" * w)
        cfor (0, obsF.dim2) { l =>
            val f: VectorD = obsF(?, l)
            val v: VectorD = obsV(?, l)
            val mf = SimulationReport.seriesMetrics (f, simF(?, l))
            val mv = SimulationReport.seriesMetrics (v, simV(?, l))
            writer.println (f"${"L" + (l + 1)}%-6s ${f.sum}%-11.0f ${simF(?, l).sum}%-11.0f ${mf.r2}%-10.4f ${mf.nrmse}%-15.2f ${mf.nmae}%-14.2f ${mv.mean}%-11.2f ${mv.simMean}%-11.2f ${mv.r2}%-10.4f ${mv.nrmse}%-16.2f ${mv.nmae}%-15.2f")
        }
        writer.println ("=" * w)
        writer.println ("Speeds in m/s, mean over the bins.  Flow in veh per 15-min bin; totals over the day window.")
    finally writer.finish ()
    println (s"Sensor10 lane report exported to: log/simulation/$filename")

    // The simulated series themselves, for the side-by-side plots (I210WGARuns.simLanes):
    // one row per bin, L1-L5 flow then L1-L5 speed, as validation_data.csv does for sensor1-9.
    val dataFile = filename.replace ("_sensor10_lanes.txt", "_sensor10_data.csv")
    val nl       = simF.dim2
    val csv      = new EasyWriter ("simulation", dataFile)
    try
        val header = (1 to nl).map (l => s"L${l}_Flow") ++ (1 to nl).map (l => s"L${l}_Speed")
        csv.println (header.mkString (","))
        cfor (0, simF.dim) { i =>
            val flows  = (0 until nl).map (l => simF(i, l).toInt.toString)
            val speeds = (0 until nl).map (l => f"${simV(i, l)}%.2f")
            csv.println ((flows ++ speeds).mkString (","))
        }
    finally csv.finish ()
    println (s"Sensor10 data exported to: log/simulation/$dataFile")
end exportI210WGASensor10
