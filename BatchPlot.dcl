// BatchPlot.dcl - dialog definition for BATCHPLOT command
batchplot : dialog {
  label = "Batch Plot  /  Batch PDF";

  : boxed_column {
    label = "Plot settings";

    : row {
      : text { label = "Printer / Plotter:"; width = 18; }
      : popup_list { key = "device"; width = 44; }
    }
    : row {
      : text { label = "Paper size:"; width = 18; }
      : popup_list { key = "paper"; width = 44; }
    }
    : row {
      : text { label = "Plot style table:"; width = 18; }
      : popup_list { key = "style"; width = 44; }
    }
    : row {
      : text { label = "Orientation:"; width = 18; }
      : radio_button { key = "portrait";  label = "Portrait"; }
      : radio_button { key = "landscape"; label = "Landscape"; }
    }
    : row {
      : toggle { key = "fit";    label = "Fit to paper"; }
      : toggle { key = "center"; label = "Center the plot"; }
      : toggle { key = "styles"; label = "Plot with plot styles"; }
      : toggle { key = "lwt";    label = "Plot lineweights"; }
    }
  }

  : boxed_column {
    label = "PDF output (used only when device is a PDF plotter)";

    : row {
      : text { label = "Folder:"; width = 10; }
      : edit_box { key = "pdfdir"; width = 46; }
      : button   { key = "browse"; label = "..."; width = 5; fixed_width = true; }
    }
    : row {
      : text { label = "File name:"; width = 10; }
      : edit_box { key = "pdfname"; width = 30; }
    }
    : toggle { key = "merge"; label = "Merge all windows into ONE pdf  (requires Ghostscript)"; }
  }

  : row {
    : button { key = "accept"; label = "Pick Windows && Plot"; is_default = true; width = 24; }
    : button { key = "cancel"; label = "Cancel"; is_cancel = true; width = 12; }
  }
}
