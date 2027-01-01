let () =
  Alcotest.run "examples" [
    ("lessons", LessonTest.cases) ;
    ("solutions", SolutionTest.cases) ;
    ("lantern", LanternTest.cases)
  ]
