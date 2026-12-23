test_that("plot 4d Venn", {
  genes <- paste("gene",1:1000,sep="")
  set.seed(20210408)
  x <- list(A=sample(genes,300),B=sample(genes,525),C=sample(genes,440),D=sample(genes,350))
  p <- ggVennDiagram(x)
  expect_is(p, "ggplot")
})

test_that("ggVennDiagram avoids label.size deprecation warning and suppresses label border", {
  old_opt <- options(lifecycle_verbosity = "warning")
  on.exit(options(old_opt), add = TRUE)

  genes <- paste("gene", 1:1000, sep = "")
  set.seed(20231214)
  x <- list(
    A = sample(genes, 300),
    B = sample(genes, 525),
    C = sample(genes, 440),
    D = sample(genes, 350)
  )
  warnings <- character()
  p <- withCallingHandlers(
    {
      plot_obj <- ggVennDiagram(x, label_size = 3)
      ggplot2::ggplot_build(plot_obj)
      plot_obj
    },
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_equal(warnings, character())
  expect_s3_class(p, "ggplot")

  label_layers <- Filter(function(l) inherits(l$geom, "GeomLabel"), p$layers)
  expect_equal(length(label_layers), 1L)
  label_layer <- label_layers[[1]]
  if ("linewidth" %in% ggplot2::GeomLabel$aesthetics()) {
    expect_equal(label_layer$aes_params$linewidth, 0)
    expect_false("label.size" %in% names(label_layer$aes_params))
  } else {
    expect_identical(label_layer$aes_params$label.size, NA)
    expect_false("linewidth" %in% names(label_layer$aes_params))
  }
})
