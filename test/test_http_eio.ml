let () =
  Alcotest.run "mcp-http-eio"
    (List.concat [
      Http_eio_tests.Handler_tests.tests;
      Http_eio_tests.Origin.tests;
      Http_eio_tests.Session.tests;
      Http_eio_tests.Sse.tests;
      Http_eio_tests.Resume.tests;
      Http_eio_tests.Misc_tests.tests;
      Http_eio_tests.Cancel_tests.tests;
    ])
