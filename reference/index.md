# Package index

## Crow-AMSAA (Power Law NHPP)

Reliability growth analysis using the Crow-AMSAA model (NHPP Power Law).
Supports least-squares and maximum-likelihood estimation.

- [`rga()`](https://paulgovan.github.io/ReliaGrowR/reference/rga.md) :
  Reliability Growth Analysis.
- [`predict_rga()`](https://paulgovan.github.io/ReliaGrowR/reference/predict_rga.md)
  : Forecast Cumulative Failures from a Reliability Growth Model
- [`overlay_rga()`](https://paulgovan.github.io/ReliaGrowR/reference/overlay_rga.md)
  : Overlay Plot for Multiple RGA Models
- [`print(`*`<rga>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/print.rga.md)
  : Print method for rga objects.
- [`plot(`*`<rga>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/plot.rga.md)
  : Plot Method for RGA Objects
- [`print(`*`<rga_predict>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/print.rga_predict.md)
  : Print Method for rga_predict Objects
- [`plot(`*`<rga_predict>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/plot.rga_predict.md)
  : Plot Method for rga_predict Objects

## Piecewise NHPP

Non-homogeneous Poisson process with automatic change-point detection
via the segmented package.

- [`nhpp()`](https://paulgovan.github.io/ReliaGrowR/reference/nhpp.md) :
  Non-Homogeneous Poisson Process Model for Repairable Systems.
- [`predict_nhpp()`](https://paulgovan.github.io/ReliaGrowR/reference/predict_nhpp.md)
  : Forecast Cumulative Events from an NHPP Model.
- [`overlay_nhpp()`](https://paulgovan.github.io/ReliaGrowR/reference/overlay_nhpp.md)
  : Overlay Plot for Multiple NHPP Models
- [`print(`*`<nhpp>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/print.nhpp.md)
  : Print Method for nhpp Objects.
- [`plot(`*`<nhpp>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/plot.nhpp.md)
  : Plot Method for nhpp Objects.
- [`print(`*`<nhpp_predict>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/print.nhpp_predict.md)
  : Print Method for nhpp_predict Objects.
- [`plot(`*`<nhpp_predict>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/plot.nhpp_predict.md)
  : Plot Method for nhpp_predict Objects.

## Duane Model

Duane log-log regression with confidence intervals.

- [`duane()`](https://paulgovan.github.io/ReliaGrowR/reference/duane.md)
  : Duane Analysis
- [`predict_duane()`](https://paulgovan.github.io/ReliaGrowR/reference/predict_duane.md)
  : Forecast MTBF from a Duane Model
- [`print(`*`<duane>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/print.duane.md)
  : Print method for duane objects.
- [`plot(`*`<duane>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/plot.duane.md)
  : Plot Method for Duane Analysis
- [`print(`*`<duane_predict>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/print.duane_predict.md)
  : Print Method for duane_predict Objects
- [`plot(`*`<duane_predict>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/plot.duane_predict.md)
  : Plot Method for duane_predict Objects

## Repairable Systems

Mean Cumulative Function (Nelson-Aalen estimator) and exposure-based
NHPP for multi-system repairable data.

- [`mcf()`](https://paulgovan.github.io/ReliaGrowR/reference/mcf.md) :
  Mean Cumulative Function for Repairable Systems.
- [`print(`*`<mcf>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/print.mcf.md)
  : Print Method for mcf Objects.
- [`plot(`*`<mcf>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/plot.mcf.md)
  : Plot Method for mcf Objects.
- [`exposure()`](https://paulgovan.github.io/ReliaGrowR/reference/exposure.md)
  : Exposure Analysis for Repairable Systems.
- [`print(`*`<exposure>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/print.exposure.md)
  : Print Method for exposure Objects.
- [`plot(`*`<exposure>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/plot.exposure.md)
  : Plot Method for exposure Objects.

## Goodness of Fit

Diagnostic plots and goodness-of-fit tests.

- [`gof()`](https://paulgovan.github.io/ReliaGrowR/reference/gof.md) :
  Goodness-of-Fit Statistics for RGA Objects
- [`print(`*`<gof>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/print.gof.md)
  : Print Method for gof Objects
- [`qqplot.rga()`](https://paulgovan.github.io/ReliaGrowR/reference/qqplot.rga.md)
  : Q-Q Plot for RGA Objects
- [`ppplot.rga()`](https://paulgovan.github.io/ReliaGrowR/reference/ppplot.rga.md)
  : P-P Plot for RGA Objects

## Reliability Demonstration Testing

Planning reliability demonstration tests.

- [`rdt()`](https://paulgovan.github.io/ReliaGrowR/reference/rdt.md) :
  Reliability Demonstration Test (RDT) Plan Calculator
- [`print(`*`<rdt>`*`)`](https://paulgovan.github.io/ReliaGrowR/reference/print.rdt.md)
  : Print method for rdt objects

## Data Utilities

Simulate failure data and convert between data formats.

- [`sim_failures()`](https://paulgovan.github.io/ReliaGrowR/reference/sim_failures.md)
  : Simulate Failures from a Conditional Weibull Model
- [`weibull_to_rga()`](https://paulgovan.github.io/ReliaGrowR/reference/weibull_to_rga.md)
  : Weibull to RGA
- [`testdata`](https://paulgovan.github.io/ReliaGrowR/reference/testdata.md)
  : Reliability Test Data

## AI Integration via MCP

Model Context Protocol server for AI-assisted analysis.

- [`rga_mcp_server()`](https://paulgovan.github.io/ReliaGrowR/reference/rga_mcp_server.md)
  : Start the ReliaGrowR MCP Server
