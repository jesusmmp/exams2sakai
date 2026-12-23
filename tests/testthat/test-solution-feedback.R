test_that("multi-line schoice and mchoice solutions preserve all lines in both feedbacks", {
  skip_if_not_installed("tth")
  tpl <- system.file("xml", "qtisakai.xml", package = "exams2sakai")
  tdir <- tempfile()
  dir.create(tdir)
  on.exit(unlink(tdir, recursive = TRUE), add = TRUE)

  for (qtype in c("schoice", "mchoice")) {
    exm <- list(
      exam1 = list(
        list(
          question = "<p>A question</p>",
          questionlist = c("A", "B", "C"),
          solution = c("<p>First line of feedback", "Second line of feedback</p>"),
          solutionlist = NULL,
          metainfo = list(
            type = qtype,
            name = "test",
            solution = c(TRUE, FALSE, FALSE),
            length = 3L
          ),
          supplements = character(0)
        )
      )
    )

    exams2sakai(exm, name = paste0("exam_", qtype), dir = tdir, zip = FALSE, converter = "ttm", template = tpl)
    doc <- xml2::read_xml(file.path(tdir, paste0("exam_", qtype, ".xml")))
    correct_fb <- xml2::xml_text(xml2::xml_find_first(doc, ".//itemfeedback[@ident='Correct']//mattext"))
    incorrect_fb <- xml2::xml_text(xml2::xml_find_first(doc, ".//itemfeedback[@ident='InCorrect']//mattext"))

    expect_equal(trimws(correct_fb), "<p>First line of feedback\nSecond line of feedback</p>")
    expect_equal(trimws(incorrect_fb), "<p>First line of feedback\nSecond line of feedback</p>")
  }
})

test_that("relfreq mchoice exercise preserves full multi-line solution without NA", {
  skip_if_not_installed("tth")
  tpl <- system.file("xml", "qtisakai.xml", package = "exams2sakai")
  tdir <- tempfile()
  dir.create(tdir)
  on.exit(unlink(tdir, recursive = TRUE), add = TRUE)

  res <- exams2sakai("relfreq", name = "exam_relfreq", dir = tdir, zip = FALSE,
    converter = "ttm", template = tpl)
  expected <- paste(res[[1]][[1]]$solution, collapse = "\n")

  doc <- xml2::read_xml(file.path(tdir, "exam_relfreq.xml"))
  correct_fb <- xml2::xml_text(xml2::xml_find_first(doc, ".//itemfeedback[@ident='Correct']//mattext"))
  incorrect_fb <- xml2::xml_text(xml2::xml_find_first(doc, ".//itemfeedback[@ident='InCorrect']//mattext"))

  expect_true(grepl(expected, correct_fb, fixed = TRUE))
  expect_true(grepl(expected, incorrect_fb, fixed = TRUE))
  expect_false(grepl("<p>NA", incorrect_fb, fixed = TRUE))
})

test_that("explicit '+' separator splits multi-line correct and incorrect feedback cleanly", {
  skip_if_not_installed("tth")
  tpl <- system.file("xml", "qtisakai.xml", package = "exams2sakai")
  tdir <- tempfile()
  dir.create(tdir)
  on.exit(unlink(tdir, recursive = TRUE), add = TRUE)

  exm <- list(
    exam1 = list(
      list(
        question = "<p>A question</p>",
        questionlist = c("A", "B"),
        solution = c("<p>Correct line 1", "Correct line 2 + Incorrect line 1", "Incorrect line 2</p>"),
        solutionlist = NULL,
        metainfo = list(
          type = "mchoice",
          name = "split_test",
          solution = c(TRUE, FALSE),
          length = 2L
        ),
        supplements = character(0)
      )
    )
  )

  exams2sakai(exm, name = "exam_split", dir = tdir, zip = FALSE, converter = "ttm", template = tpl)
  doc <- xml2::read_xml(file.path(tdir, "exam_split.xml"))
  correct_fb <- xml2::xml_text(xml2::xml_find_first(doc, ".//itemfeedback[@ident='Correct']//mattext"))
  incorrect_fb <- xml2::xml_text(xml2::xml_find_first(doc, ".//itemfeedback[@ident='InCorrect']//mattext"))

  expect_match(correct_fb, "<p>Correct line 1\nCorrect line 2 </p>", fixed = TRUE)
  expect_match(incorrect_fb, "<p> Incorrect line 1\nIncorrect line 2</p>", fixed = TRUE)
})

test_that("mathematical '+' inside math expressions does not split solution feedback", {
  skip_if_not_installed("tth")
  tpl <- system.file("xml", "qtisakai.xml", package = "exams2sakai")
  tdir <- tempfile()
  dir.create(tdir)
  on.exit(unlink(tdir, recursive = TRUE), add = TRUE)

  exm <- list(
    exam1 = list(
      list(
        question = "<p>A math question</p>",
        questionlist = c("A", "B"),
        solution = c(
          "<p>Line 1: <span class=\"math inline\">\\(y_i = \\beta_0 + \\beta_1 x_i\\)</span>",
          "Line 2 with <math xmlns=\"http://www.w3.org/1998/Math/MathML\"><mrow><mn>1</mn><mo>+</mo><mn>1</mn></mrow></math></p>"
        ),
        solutionlist = NULL,
        metainfo = list(
          type = "schoice",
          name = "math_test",
          solution = c(TRUE, FALSE),
          length = 2L
        ),
        supplements = character(0)
      )
    )
  )

  expected <- paste(
    "<p>Line 1: <span class=\"math inline\">\\(y_i = \\beta_0 + \\beta_1 x_i\\)</span>",
    "Line 2 with <math xmlns=\"http://www.w3.org/1998/Math/MathML\"><mrow><mn>1</mn><mo>+</mo><mn>1</mn></mrow></math></p>",
    sep = "\n"
  )

  exams2sakai(exm, name = "exam_math", dir = tdir, zip = FALSE, converter = "ttm", template = tpl)
  doc <- xml2::read_xml(file.path(tdir, "exam_math.xml"))
  correct_fb <- xml2::xml_text(xml2::xml_find_first(doc, ".//itemfeedback[@ident='Correct']//mattext"))
  incorrect_fb <- xml2::xml_text(xml2::xml_find_first(doc, ".//itemfeedback[@ident='InCorrect']//mattext"))

  expect_equal(trimws(correct_fb), expected)
  expect_equal(trimws(incorrect_fb), expected)
})

test_that("'+' inside HTML tags and attributes does not split solution feedback", {
  skip_if_not_installed("tth")
  tpl <- system.file("xml", "qtisakai.xml", package = "exams2sakai")
  tdir <- tempfile()
  dir.create(tdir)
  on.exit(unlink(tdir, recursive = TRUE), add = TRUE)

  sol_html <- c(
    "<p>See <img src=\"data:image/png;base64,abc+def+ghi==\" alt=\"plot\"/>",
    "and <a href=\"https://example.com/?a=1+2\">details</a>.</p>"
  )
  expected <- paste(sol_html, collapse = "\n")

  exm <- list(
    exam1 = list(
      list(
        question = "<p>A plot question</p>",
        questionlist = c("A", "B"),
        solution = sol_html,
        solutionlist = NULL,
        metainfo = list(
          type = "mchoice",
          name = "html_attr_test",
          solution = c(TRUE, FALSE),
          length = 2L
        ),
        supplements = character(0)
      )
    )
  )

  exams2sakai(exm, name = "exam_html_attr", dir = tdir, zip = FALSE, converter = "ttm", template = tpl)
  doc <- xml2::read_xml(file.path(tdir, "exam_html_attr.xml"))
  correct_fb <- xml2::xml_text(xml2::xml_find_first(doc, ".//itemfeedback[@ident='Correct']//mattext"))
  incorrect_fb <- xml2::xml_text(xml2::xml_find_first(doc, ".//itemfeedback[@ident='InCorrect']//mattext"))

  expect_equal(trimws(correct_fb), expected)
  expect_equal(trimws(incorrect_fb), expected)
})

test_that("standalone '+' paragraph and plain-text '+' split without broken tags", {
  skip_if_not_installed("tth")
  tpl <- system.file("xml", "qtisakai.xml", package = "exams2sakai")
  tdir <- tempfile()
  dir.create(tdir)
  on.exit(unlink(tdir, recursive = TRUE), add = TRUE)

  exm_p <- list(
    exam1 = list(
      list(
        question = "<p>Q</p>",
        questionlist = c("A", "B"),
        solution = c("<p>Correct para</p>", "<p>+</p>", "<p>Incorrect para</p>"),
        solutionlist = NULL,
        metainfo = list(type = "schoice", name = "p_test", solution = c(TRUE, FALSE), length = 2L),
        supplements = character(0)
      )
    )
  )
  exams2sakai(exm_p, name = "exam_p", dir = tdir, zip = FALSE, converter = "ttm", template = tpl)
  doc_p <- xml2::read_xml(file.path(tdir, "exam_p.xml"))
  expect_equal(trimws(xml2::xml_text(xml2::xml_find_first(doc_p, ".//itemfeedback[@ident='Correct']//mattext"))),
    "<p>Correct para</p>")
  expect_equal(trimws(xml2::xml_text(xml2::xml_find_first(doc_p, ".//itemfeedback[@ident='InCorrect']//mattext"))),
    "<p>Incorrect para</p>")

  exm_txt <- list(
    exam1 = list(
      list(
        question = "Q",
        questionlist = c("A", "B"),
        solution = c("Correct line 1", "Correct line 2 + Incorrect line 1", "Incorrect line 2"),
        solutionlist = NULL,
        metainfo = list(type = "mchoice", name = "txt_test", solution = c(TRUE, FALSE), length = 2L),
        supplements = character(0)
      )
    )
  )
  exams2sakai(exm_txt, name = "exam_txt", dir = tdir, zip = FALSE, converter = "ttm", template = tpl)
  doc_txt <- xml2::read_xml(file.path(tdir, "exam_txt.xml"))
  expect_equal(trimws(xml2::xml_text(xml2::xml_find_first(doc_txt, ".//itemfeedback[@ident='Correct']//mattext"))),
    "Correct line 1\nCorrect line 2")
  expect_equal(trimws(xml2::xml_text(xml2::xml_find_first(doc_txt, ".//itemfeedback[@ident='InCorrect']//mattext"))),
    "Incorrect line 1\nIncorrect line 2")

  exm_crlf <- list(
    exam1 = list(
      list(
        question = "<p>Q</p>",
        questionlist = c("A", "B"),
        solution = "<p>Correct</p>\r\n<p>+</p>\r\n<p>Incorrect</p>",
        solutionlist = NULL,
        metainfo = list(type = "schoice", name = "crlf_test", solution = c(TRUE, FALSE), length = 2L),
        supplements = character(0)
      )
    )
  )
  exams2sakai(exm_crlf, name = "exam_crlf", dir = tdir, zip = FALSE, converter = "ttm", template = tpl)
  doc_crlf <- xml2::read_xml(file.path(tdir, "exam_crlf.xml"))
  expect_equal(trimws(xml2::xml_text(xml2::xml_find_first(doc_crlf, ".//itemfeedback[@ident='Correct']//mattext"))),
    "<p>Correct</p>")
  expect_equal(trimws(xml2::xml_text(xml2::xml_find_first(doc_crlf, ".//itemfeedback[@ident='InCorrect']//mattext"))),
    "<p>Incorrect</p>")
})

test_that("empty, NULL, and num solutions produce valid feedback without NA", {
  skip_if_not_installed("tth")
  tpl <- system.file("xml", "qtisakai.xml", package = "exams2sakai")
  tdir <- tempfile()
  dir.create(tdir)
  on.exit(unlink(tdir, recursive = TRUE), add = TRUE)

  for (sol in list(NULL, "")) {
    exm <- list(
      exam1 = list(
        list(
          question = "Q",
          questionlist = c("A", "B"),
          solution = sol,
          solutionlist = NULL,
          metainfo = list(type = "schoice", name = "empty_test", solution = c(TRUE, FALSE), length = 2L),
          supplements = character(0)
        )
      )
    )
    exams2sakai(exm, name = "exam_empty", dir = tdir, zip = FALSE, converter = "ttm", template = tpl)
    doc <- xml2::read_xml(file.path(tdir, "exam_empty.xml"))
    expect_equal(trimws(xml2::xml_text(xml2::xml_find_first(doc, ".//itemfeedback[@ident='Correct']//mattext"))), "")
    expect_equal(trimws(xml2::xml_text(xml2::xml_find_first(doc, ".//itemfeedback[@ident='InCorrect']//mattext"))), "")
  }

  exams2sakai("regression", name = "exam_num", dir = tdir, zip = FALSE, converter = "ttm", template = tpl)
  doc_num <- xml2::read_xml(file.path(tdir, "exam_num.xml"))
  expect_equal(
    xml2::xml_text(xml2::xml_find_first(doc_num, ".//itemfeedback[@ident='Correct']//mattext")),
    xml2::xml_text(xml2::xml_find_first(doc_num, ".//itemfeedback[@ident='InCorrect']//mattext"))
  )
})
