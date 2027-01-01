let () =
  Alcotest.run "hyperzeux.kit" [
    ("Walking", WalkingTest.cases) ;
    ("Player", PlayerTest.cases) ;
    ("BumpBot", BumpBotTest.cases) ;
    ("Trigger", TriggerTest.cases) ;
    ("Acquisition", AcquisitionTest.cases) ;
    ("Speech", SpeechTest.cases) ;
    ("Maestro", MaestroTest.cases) ;
    ("WorldCamera", WorldCameraTest.cases) ;
    ("GlobalBundle", GlobalBundleTest.cases) ;
  ]
