package scalation
package simulation
package process
package model
package calroute101

import scalation.mathstat.*


@main def flowMesoVsMicro (): Unit =


    // Paths are relative to DATA_DIR (data/).  Sensor 1 of CalRoute101_3 is VDS 401112 (Donald Doyle).
    val pems_sensor1 = "Mainline_VDS_Donald_Doyle/1-401112ML.csv"
//    val meso_flow  = "../log/simulation/donalddoyle/meso/run_1791042159414_225a3726-1923-4084-b9f6-8da344f5f31c_validation_data.csv"    // CalRoute101_3_fullMeso
//    val micro_flow = "../log/simulation/donalddoyle/micro/run_1791041931586_155e8ba9-b6f4-4649-b119-3348d5948a65_validation_data.csv"   // CalRoute101_3 (asymmetric MOBIL)


//  val meso_flow = "../log/simulation/donalddoyle/meso/baseline/run_1790647033619_0fa8971d-7647-49f1-bd18-d342645cee83_validation_data.csv" // CalRoute101_3_fullMeso
    val meso_flow = "../log/simulation/donalddoyle/meso/run_1796598171055_6c842887-704e-4934-ab48-17449f86f664_validation_data.csv"   // Dec 6 run
//  val micro_flow = "../log/simulation/donalddoyle/micro/baseline/run_1790646441479_53003381-ec03-4d22-8b60-71050120ba06_validation_data.csv"
    val micro_flow = "../log/simulation/donalddoyle/micro/run_1796598054906_a72b1716-89f9-4bfb-8d25-82aa9679c0f4_validation_data.csv"   // Dec 6 run
    //val mixed_flow = "../log/simulation/donalddoyle/mixed/run_1791042146806_e4eb2909-4d50-4882-91c1-3b9ac1eabe12_validation_data.csv"   // CalRoute101_3_withMeso (asymmetric MOBIL)

    val readPems  = MatrixD.load (pems_sensor1)                 // col 0 = date, then (flow, speed) per lane, total, avg
    val readMeso  = MatrixD.load (meso_flow, skip = 1)          // skip the header row; cols 0-3 = S1L1..S1L4_Flow
    val readMicro = MatrixD.load (micro_flow, skip = 1)
    //val readMixed = MatrixD.load (mixed_flow, skip = 1)

    val pemsFlow  = readPems(?, VectorI (1, 3, 5, 7))           // lane 1-4 flows, the same columns the validation uses
    val mesoFlow  = readMeso(?, 0 until 4)
    val microFlow = readMicro(?, 0 until 4)
    //val mixedFlow = readMixed(?, 0 until 4)

    val time = VectorD.range (0, pemsFlow.dim) * 15.0           // minutes after 6:00, one point per 15-min bin
    val zero = new VectorD (time.dim)                           // baseline so the y-axis starts at 0 (PlotM uses the data min)

    // one plot per lane: PeMS vs Micro vs Meso
    for lane <- 0 until 4 do
        new PlotM (time, MatrixD (pemsFlow(?, lane), microFlow(?, lane), mesoFlow(?, lane), zero),
                   Array ("PeMS", "Micro", "Meso"), s"Sensor 1 Lane ${lane + 1}: Flow Over Time", lines = true)


//    // one plot per lane: PeMS vs Micro
//    for lane <- 0 until 4 do
//        new PlotM (time, MatrixD (pemsFlow(?, lane), microFlow(?, lane), zero),
//                   Array ("PeMS", "Micro"), s"Sensor 1 Lane ${lane + 1}: PeMS vs Micro Flow", lines = true)

//    // one plot per lane: PeMS vs Meso
//    for lane <- 0 until 4 do
//        new PlotM (time, MatrixD (pemsFlow(?, lane), mesoFlow(?, lane), zero),
//                   Array ("PeMS", "Meso"), s"Sensor 1 Lane ${lane + 1}: PeMS vs Meso Flow", lines = true)
//
//    // one plot per lane: PeMS vs Mixed
//    for lane <- 0 until 4 do
//        new PlotM (time, MatrixD (pemsFlow(?, lane), mixedFlow(?, lane), zero),
//                   Array ("PeMS", "Mixed"), s"Sensor 1 Lane ${lane + 1}: PeMS vs Mixed Flow", lines = true

    // all four lanes per source
//    new PlotM (time, pemsFlow.transpose,  Array ("L1", "L2", "L3", "L4"), "Sensor 1 PeMS flow by lane", lines = true)
//    new PlotM (time, microFlow.transpose, Array ("L1", "L2", "L3", "L4"), "Sensor 1 Micro flow by lane", lines = true)
//    new PlotM (time, mesoFlow.transpose,  Array ("L1", "L2", "L3", "L4"), "Sensor 1 Meso flow by lane", lines = true)


end flowMesoVsMicro


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Same plots as `flowMesoVsMicro`, but for ANY sensor (1..5): one plot per lane,
 *  PeMS vs Micro vs Meso vs Mixed.  Meso and Mixed only overlap at sensor 1
 *  (seg 0 is the same meso link in both); from sensor 2 on they separate.
 *  > runMain scalation.simulation.process.model.calroute101.flowBySensor
 */
@main def flowBySensor (): Unit =

    val sensor = 2                                              // which detector to plot: 1 .. 5

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    //  Files: PeMS file for this sensor + the three simulation runs
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    val pemsFiles  = Array ("1-401112ML.csv", "2-401104ML.csv", "3-400712ML.csv",
                            "4-400450ML.csv", "5-407463ML.csv")              // sensor 1..5 (Donald Doyle)
    val pems_file  = "Mainline_VDS_Donald_Doyle/" + pemsFiles(sensor - 1)    // pick this sensor's file
//    val meso_flow  = "../log/simulation/donalddoyle/meso/run_1791042159414_225a3726-1923-4084-b9f6-8da344f5f31c_validation_data.csv"    // CalRoute101_3_fullMeso
//    val micro_flow = "../log/simulation/donalddoyle/micro/run_1791041931586_155e8ba9-b6f4-4649-b119-3348d5948a65_validation_data.csv"   // CalRoute101_3 (asymmetric MOBIL)
//    val mixed_flow = "../log/simulation/donalddoyle/mixed/run_1791042146806_e4eb2909-4d50-4882-91c1-3b9ac1eabe12_validation_data.csv"   // CalRoute101_3_withMeso (asymmetric MOBIL)


//  val meso_flow = "../log/simulation/donalddoyle/meso/baseline/run_1790647033619_0fa8971d-7647-49f1-bd18-d342645cee83_validation_data.csv" // baseline full meso
//  val micro_flow = "../log/simulation/donalddoyle/micro/baseline/run_1790646441479_53003381-ec03-4d22-8b60-71050120ba06_validation_data.csv"  // baseline micro
//  val meso_flow  = "../log/simulation/donalddoyle/meso/run_1791222291028_bfac4e3a-74e3-4ee1-a7d5-aab9ec8c1240_validation_data.csv"    // CalRoute101_3_fullMeso (car v0, running part, queue bound)
    val meso_flow  = "../log/simulation/donalddoyle/meso/run_1796598171055_6c842887-704e-4934-ab48-17449f86f664_validation_data.csv"   // Dec 6 run
//  val micro_flow = "../log/simulation/donalddoyle/micro/run_1791212068490_d2a4030c-d320-479a-8344-2ab535ce0104_validation_data.csv"   // CalRoute101_3 (simple lane rule)
    val micro_flow = "../log/simulation/donalddoyle/micro/run_1796598054906_a72b1716-89f9-4bfb-8d25-82aa9679c0f4_validation_data.csv"   // Dec 6 run
    val mixed_flow = "../log/simulation/donalddoyle/mixed/run_1796598104542_98ea5ed3-dd4d-4238-865a-79dfb7a51043_validation_data.csv"   // Dec 6 run
    val osmMix_flow = "../log/simulation/donalddoyle/osmMix/run_1792472358910_6c379f15-ccc9-4317-ac2e-b2b2168279ae_validation_data.csv" // CalRouteMix101_3 (OSM builder)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    //  Load and slice: 4 lane-flow columns for this sensor
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    val readPems   = MatrixD.load (pems_file)                   // col 0 = date, then (flow, speed) per lane
    val readMeso   = MatrixD.load (meso_flow, skip = 1)         // skip the header row
    val readMicro  = MatrixD.load (micro_flow, skip = 1)
    val readMixed  = MatrixD.load (mixed_flow, skip = 1)
    val readOsmMix = MatrixD.load (osmMix_flow, skip = 1)

    val cols      = (sensor - 1) * 4 until sensor * 4           // this sensor's lane flows: S1 = 0-3, S2 = 4-7, …

    val pemsFlow   = readPems(?, VectorI (1, 3, 5, 7))          // same columns in every PeMS file
    val mesoFlow   = readMeso(?, cols)
    val microFlow  = readMicro(?, cols)
    val mixedFlow  = readMixed(?, cols)
    val osmMixFlow = readOsmMix(?, cols)

    // actual - mean

    val lane1flowV = pemsFlow(?, 0)
    val lane2flowV = pemsFlow(?, 1)
    val lane3flowV = pemsFlow(?, 2)
    val lane4flowV = pemsFlow(?, 3)


    // ::::::::::::::::::::::::::::::
    val lane1flowVP = microFlow(?, 0)
    val lane2flowVP = microFlow(?, 1)
    val lane3flowVP = microFlow(?, 2)
    val lane4flowVP = microFlow(?, 3)
//
//    println(s"the flow $lane1flowV")
//
    val sst_lane1 = (lane1flowV - lane1flowV.mean).normSq
    val sst_lane2 = (lane2flowV - lane2flowV.mean).normSq
    val sst_lane3 = (lane3flowV - lane3flowV.mean).normSq
    val sst_lane4 = (lane4flowV - lane4flowV.mean).normSq

    //:::::::::::::::::::::::::::::::::::::::::::::::::::
    val sse_laneM1 = (lane1flowV - lane1flowVP).normSq
    val sse_laneM2 = (lane2flowV - lane2flowVP).normSq
    val sse_laneM3 = (lane3flowV - lane3flowVP).normSq
    val sse_laneM4 = (lane4flowV - lane4flowVP).normSq

    val r_sq1 = 1 - sse_laneM1 / sst_lane1
    val r_sq2 = 1 - sse_laneM2 / sst_lane2
    val r_sq3 = 1 - sse_laneM3 / sst_lane3
    val r_sq4 = 1 - sse_laneM4 / sst_lane4

    

//    println(s" the sst for each lanes $sst_lane1 , $sst_lane2, $sst_lane3, $sst_lane4")
//    println(s" the sse for each lanes $sse_laneM1 , $sse_laneM2, $sse_laneM3, $sse_laneM4")
//    println(s" the r_sq for each lanes $r_sq1 , $r_sq2, $r_sq3, $r_sq4")


    val time = VectorD.range (0, pemsFlow.dim) * 15.0           // minutes after 6:00, one point per 15-min bin
    val zero = new VectorD (time.dim)                           // baseline so the y-axis starts at 0

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    //  Plot: one window per lane
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
//    for lane <- 0 until 4 do
//        new PlotM (time, MatrixD (pemsFlow(?, lane), microFlow(?, lane), mesoFlow(?, lane),
//                                  mixedFlow(?, lane), osmMixFlow(?, lane), zero),
//                   Array ("PeMS", "Micro", "Meso", "Mixed", "OSM Mix"),
//                   s"Sensor $sensor Lane ${lane + 1}: Flow Over Time", lines = true)

    for lane <- 0 until 4 do
        new PlotM (time, MatrixD (pemsFlow(?, lane), microFlow(?, lane), mesoFlow(?, lane),
            mixedFlow(?, lane), osmMixFlow(?, lane), zero),
            Array ("PeMS", "Micro", "Meso", "Mixed", "OSM Mix"),
            s"Sensor $sensor Lane ${lane + 1}: Flow Over Time", lines = true)

end flowBySensor


//::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
/** Speed comparison for ANY sensor (1..5): one plot per lane, PeMS vs Micro vs Meso,
 *  all in m/s.  Uses the same runs as `flowBySensor`.
 *  > runMain scalation.simulation.process.model.calroute101.speedBySensor
 */
@main def speedBySensor (): Unit =

    val sensor = 2                                              // which detector to plot: 1 .. 5

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    //  Files: PeMS file for this sensor + the simulation runs (meso speed cap, simple lane rule)
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    val pemsFiles  = Array ("1-401112ML.csv", "2-401104ML.csv", "3-400712ML.csv",
                            "4-400450ML.csv", "5-407463ML.csv")              // sensor 1..5 (Donald Doyle)
    val pems_file  = "Mainline_VDS_Donald_Doyle/" + pemsFiles(sensor - 1)    // pick this sensor's file
//  val meso_file  = "../log/simulation/donalddoyle/meso/baseline/run_1790647033619_0fa8971d-7647-49f1-bd18-d342645cee83_validation_data.csv"   // baseline full meso
//  val micro_file = "../log/simulation/donalddoyle/micro/baseline/run_1790646441479_53003381-ec03-4d22-8b60-71050120ba06_validation_data.csv"  // baseline micro
//  val meso_file  = "../log/simulation/donalddoyle/meso/run_1791222291028_bfac4e3a-74e3-4ee1-a7d5-aab9ec8c1240_validation_data.csv"    // CalRoute101_3_fullMeso (car v0, running part, queue bound)
    val meso_file  = "../log/simulation/donalddoyle/meso/run_1796598171055_6c842887-704e-4934-ab48-17449f86f664_validation_data.csv"   // Dec 6 run
//  val micro_file = "../log/simulation/donalddoyle/micro/run_1791212068490_d2a4030c-d320-479a-8344-2ab535ce0104_validation_data.csv"   // CalRoute101_3 (simple lane rule)
    val micro_file = "../log/simulation/donalddoyle/micro/run_1796598054906_a72b1716-89f9-4bfb-8d25-82aa9679c0f4_validation_data.csv"   // Dec 6 run
//  val mixed_file = "../log/simulation/donalddoyle/mixed/run_1791222266530_a76f5cae-06c7-46e9-96cf-108f273fe97e_validation_data.csv"   // CalRoute101_3_withMeso (car v0, running part, queue bound)
    //val mixed_file = "../log/simulation/donalddoyle/mixed/run_1796598104542_98ea5ed3-dd4d-4238-865a-79dfb7a51043_validation_data.csv"   // Dec 6 run
    //val osmMix_file = "../log/simulation/donalddoyle/osmMix/run_1792472358910_6c379f15-ccc9-4317-ac2e-b2b2168279ae_validation_data.csv" // CalRouteMix101_3 (OSM builder)

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    //  Load and slice: 4 lane-speed columns for this sensor
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    val readPems   = MatrixD.load (pems_file)                   // col 0 = date, then (flow, speed) per lane
    val readMeso   = MatrixD.load (meso_file, skip = 1)         // skip the header row
    val readMicro  = MatrixD.load (micro_file, skip = 1)
    //val readMixed  = MatrixD.load (mixed_file, skip = 1)
    //val readOsmMix = MatrixD.load (osmMix_file, skip = 1)

    val colSpeed    = 20 + (sensor - 1) * 4 until 20 + sensor * 4   // sim lane speeds: S1 = 20-23, S2 = 24-27, …
    val pemsSpeed   = readPems(?, VectorI (2, 4, 6, 8)) * 0.44704   // PeMS lane speeds, mph -> m/s (sim is m/s)
    val mesoSpeed   = readMeso(?, colSpeed)
    val microSpeed  = readMicro(?, colSpeed)
    //val mixedSpeed  = readMixed(?, colSpeed)
    //val osmMixSpeed = readOsmMix(?, colSpeed)

    val time = VectorD.range (0, pemsSpeed.dim) * 15.0          // minutes after 6:00, one point per 15-min bin
    val zero = new VectorD (time.dim)                           // baseline so the y-axis starts at 0

    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
    //  Plot: one window per lane
    //::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::::
//    for lane <- 0 until 4 do
//        new PlotM (time, MatrixD (pemsSpeed(?, lane), microSpeed(?, lane), mesoSpeed(?, lane),
//                                  mixedSpeed(?, lane), osmMixSpeed(?, lane), zero),
//                   Array ("PeMS", "Micro", "Meso", "Mixed", "OSM Mix"),
//                   s"Sensor $sensor Lane ${lane + 1}: Speed Over Time (m/s)", lines = true)

    for lane <- 0 until 4 do
        new PlotM (time, MatrixD (pemsSpeed(?, lane), microSpeed(?, lane), mesoSpeed(?, lane), zero),
            Array ("PeMS", "Micro", "Meso"),
            s"Sensor $sensor Lane ${lane + 1}: Speed Over Time (m/s)", lines = true)

end speedBySensor


@main def speedProfile(): Unit =

  
    // get the path in which the data is located for all the models
    val pemsFiles = Array("1-401112ML.csv", "2-401104ML.csv", "3-400712ML.csv",
        "4-400450ML.csv", "5-407463ML.csv")
    
    val pems_file = for s <- 1 to 5 yield MatrixD.load("Mainline_VDS_Donald_Doyle/" + pemsFiles(s - 1))
    


//  val mixed_path =  "../log/simulation/donalddoyle/mixed/run_1791222266530_a76f5cae-06c7-46e9-96cf-108f273fe97e_validation_data.csv"   // SIMPLE, after speed fix
//  val micro_path =  "../log/simulation/donalddoyle/micro/run_1791212068490_d2a4030c-d320-479a-8344-2ab535ce0104_validation_data.csv"   // SIMPLE
//  val meso_path =   "../log/simulation/donalddoyle/meso/run_1791222291028_bfac4e3a-74e3-4ee1-a7d5-aab9ec8c1240_validation_data.csv"    // after speed fix
//  val mixed_path =  "../log/simulation/donalddoyle/mixed/mobile-run/run_1791752551105_fa12a8cd-9974-45b3-9430-686815b0df9c_validation_data.csv"   // MOBIL, after speed fix
    val mixed_path =  "../log/simulation/donalddoyle/mixed/run_1796598104542_98ea5ed3-dd4d-4238-865a-79dfb7a51043_validation_data.csv"   // Dec 6 run
//  val micro_path =  "../log/simulation/donalddoyle/micro/mobile-run/run_1791752505189_b315dc01-910a-48d9-8ba0-ceeb1b5892d0_validation_data.csv"   // MOBIL
    val micro_path =  "../log/simulation/donalddoyle/micro/run_1796598054906_a72b1716-89f9-4bfb-8d25-82aa9679c0f4_validation_data.csv"   // Dec 6 run
//  val meso_path =   "../log/simulation/donalddoyle/meso/mobile-run/run_1791752571728_92ba9140-5635-4d1b-8436-d335b8ca414b_validation_data.csv"    // after speed fix (no lane changes)
    val meso_path =   "../log/simulation/donalddoyle/meso/run_1796598171055_6c842887-704e-4934-ab48-17449f86f664_validation_data.csv"   // Dec 6 run
    val osmMix_path = "../log/simulation/donalddoyle/osmMix/run_1792472358910_6c379f15-ccc9-4317-ac2e-b2b2168279ae_validation_data.csv" // CalRouteMix101_3 (OSM builder)

    //load this into a MatrixD (simulation files: once, outside the loop)
    val micro_Mat  =  MatrixD.load(micro_path , skip = 1)
    val meso_Mat  =  MatrixD.load(meso_path , skip = 1)
    val mixe_Mat  =  MatrixD.load(mixed_path , skip = 1)
    val osm_Mat   =  MatrixD.load(osmMix_path , skip = 1)

    val lane = 1                                                // 0..3: which lane (1 = lane 2)

    // one point per sensor: the day's mean speed for this lane
    val pems_prof  = new VectorD (5)
    val micro_prof = new VectorD (5)
    val meso_prof  = new VectorD (5)
    val mixe_prof  = new VectorD (5)
    val osm_prof   = new VectorD (5)

    for s <- 1 to 5 do
        val colSpeed = 20 + (s - 1) * 4 until 20 + s * 4                  // sim lane speeds for sensor s

        val pems_speed_col  = pems_file(s - 1)(?, VectorI (2, 4, 6, 8)) * 0.44704   // PeMS speeds, mph -> m/s
        val micro_speed_col = micro_Mat (?, colSpeed)
        val meso_speed_col  = meso_Mat (?, colSpeed)
        val mixe_speed_col  = mixe_Mat (?, colSpeed)
        val osm_speed_col   = osm_Mat (?, colSpeed)

        pems_prof(s - 1)  = pems_speed_col.mean(lane)                    // column means, then pick the lane
        micro_prof(s - 1) = micro_speed_col.mean(lane)
        meso_prof(s - 1)  = meso_speed_col.mean(lane)
        mixe_prof(s - 1)  = mixe_speed_col.mean(lane)
        osm_prof(s - 1)   = osm_speed_col.mean(lane)
    end for

    val x    = VectorD (1, 2, 3, 4, 5)                           // sensor number along the corridor
    val zero = new VectorD (5)                                   // baseline so the y-axis starts at 0
    new PlotM (x, MatrixD (pems_prof, micro_prof, meso_prof, mixe_prof, osm_prof, zero),
               Array ("PeMS", "Micro", "Meso", "Mixed", "OSM Mix"), s"Lane ${lane + 1}: Mean Speed by Sensor (m/s)", lines = true)

end speedProfile


@main def flowProfile(): Unit =

    // get the path in which the data is located for all the models
    val pemsFiles = Array("1-401112ML.csv", "2-401104ML.csv", "3-400712ML.csv",
        "4-400450ML.csv", "5-407463ML.csv")

    val pems_file = for s <- 1 to 5 yield MatrixD.load("Mainline_VDS_Donald_Doyle/" + pemsFiles(s - 1))

//  val mixed_path =  "../log/simulation/donalddoyle/mixed/run_1791222266530_a76f5cae-06c7-46e9-96cf-108f273fe97e_validation_data.csv"   // SIMPLE, after speed fix
//  val micro_path =  "../log/simulation/donalddoyle/micro/run_1791212068490_d2a4030c-d320-479a-8344-2ab535ce0104_validation_data.csv"   // SIMPLE
//  val meso_path =   "../log/simulation/donalddoyle/meso/run_1791222291028_bfac4e3a-74e3-4ee1-a7d5-aab9ec8c1240_validation_data.csv"    // after speed fix
//  val mixed_path =  "../log/simulation/donalddoyle/mixed/mobile-run/run_1791752551105_fa12a8cd-9974-45b3-9430-686815b0df9c_validation_data.csv"   // MOBIL, after speed fix
    val mixed_path =  "../log/simulation/donalddoyle/mixed/run_1796598104542_98ea5ed3-dd4d-4238-865a-79dfb7a51043_validation_data.csv"   // Dec 6 run
//  val micro_path =  "../log/simulation/donalddoyle/micro/mobile-run/run_1791752505189_b315dc01-910a-48d9-8ba0-ceeb1b5892d0_validation_data.csv"   // MOBIL
    val micro_path =  "../log/simulation/donalddoyle/micro/run_1796598054906_a72b1716-89f9-4bfb-8d25-82aa9679c0f4_validation_data.csv"   // Dec 6 run
//  val meso_path =   "../log/simulation/donalddoyle/meso/mobile-run/run_1791752571728_92ba9140-5635-4d1b-8436-d335b8ca414b_validation_data.csv"    // after speed fix (no lane changes)
    val meso_path =   "../log/simulation/donalddoyle/meso/run_1796598171055_6c842887-704e-4934-ab48-17449f86f664_validation_data.csv"   // Dec 6 run
    val osmMix_path = "../log/simulation/donalddoyle/osmMix/run_1792472358910_6c379f15-ccc9-4317-ac2e-b2b2168279ae_validation_data.csv" // CalRouteMix101_3 (OSM builder)

    //load this into a MatrixD
    val micro_Mat  =  MatrixD.load(micro_path , skip = 1)
    val meso_Mat  =  MatrixD.load(meso_path , skip = 1)
    val mixe_Mat  =  MatrixD.load(mixed_path , skip = 1)
    val osm_Mat   =  MatrixD.load(osmMix_path , skip = 1)

    val lane = 3                                                // 0..3: which lane (1 = lane 2)

    // one point per sensor: the day's mean flow (veh per 15 min) for this lane
    val pems_prof  = new VectorD (5)
    val micro_prof = new VectorD (5)
    val meso_prof  = new VectorD (5)
    val mixe_prof  = new VectorD (5)
    val osm_prof   = new VectorD (5)

    for s <- 1 to 5 do
        val colFlow = (s - 1) * 4 until s * 4                             // sim lane flows for sensor s

        val pems_flow_col  = pems_file(s - 1)(?, VectorI (1, 3, 5, 7))    // PeMS flows, same unit as sim
        val micro_flow_col = micro_Mat (?, colFlow)
        val meso_flow_col  = meso_Mat (?, colFlow)
        val mixe_flow_col  = mixe_Mat (?, colFlow)
        val osm_flow_col   = osm_Mat (?, colFlow)

        pems_prof(s - 1)  = pems_flow_col.mean(lane)                     // column means, then pick the lane
        micro_prof(s - 1) = micro_flow_col.mean(lane)
        meso_prof(s - 1)  = meso_flow_col.mean(lane)
        mixe_prof(s - 1)  = mixe_flow_col.mean(lane)
        osm_prof(s - 1)   = osm_flow_col.mean(lane)
    end for

    val x    = VectorD (1, 2, 3, 4, 5)                           // sensor number along the corridor
    val zero = new VectorD (5)                                   // baseline so the y-axis starts at 0
    new PlotM (x, MatrixD (pems_prof, micro_prof, meso_prof, mixe_prof, osm_prof, zero),
               Array ("PeMS", "Micro", "Meso", "Mixed", "OSM Mix"), s"Lane ${lane + 1}: Mean Flow by Sensor (veh/15 min)", lines = true)

end flowProfile
//
////
////My idea: for the paper .
////We will discuss micro simulation and meso simulation,
////we will then talk about the mixed resolution and the advantange
////  of using this two models to save coomputation.
////
////I have a simple table on the paper that shows time, memory etc
////  We will present out meso model concept and the mizee resolution concept
////  we will then present the algo
////we will then compare mixed, micro and meso using the Donald Doyde corrirror
////  and present all the 3 results using all the sensors
////  We will then present the Full EatonMini Model (no contra flow) to show
////proof of concepts, We will report all these time to load etc
////because Pems does not hav all data we might not do more than than
////we will show that on a single computer (this one) we are able to
////run all these (I have the list of the table and we will benchmark it).
////  this is enough for this paper for now. WSC or ANNSIM or A Jornal will take the contra flwo
//////
//Limits to state in the paper (from the code and data, so nobody finds them for you):
//    - SR-134 ramps have no PeMS data, and several I-210 ramps are filled with the mean of same-direction ramps.
//    - Every source takes its starting speed from the westbound anchor.
//    - Eastbound starts at its first station, not at the box edge.
//      - Sinks are area exits only, with no home destinations yet.
//    - Eaton is shown for scale, not validated against PeMS. Your outline already frames it that way, which is the honest position.
//
//      Two points on the outline
//
//    1. Consider adding the OSM mix result. CalRouteMix101_3, built automatically from OSM, reproduces the hand-built classic mixed model on the same sensors: fitness 7.19 against 7.61, and flow NRMSE 1.72 for both, from your run summaries. That's the bridge between the Donald Doyle validation and the Eaton scale demo. It shows the builder that makes Eaton produces a valid corridor, not just a large one. Without it, a reviewer can fairly ask whether Eaton's network is trustworthy.
//    2. Leaving Eaton validation for later is sound for this paper. It's still worth noting for the journal version: PeMS has mainline data at 27 I-210 W, 23 I-210 E and 13 SR-134 W stations, so a later Eaton validation is possible. It would need sensors split onto edges, the same way CalRouteMix does it.