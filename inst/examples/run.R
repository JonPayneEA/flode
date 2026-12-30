# {{NAME}}: from the inception report to a calibrated model.
#
# Run it a part at a time, not all at once: each part has something to read or fill in first.
# Running a part again is safe. It brings its own reports up to date and leaves your data alone.

library(flode)
folder <- {{FOLDER}}   # change this if you move the folder

# ---- 1. The inception report ------------------------------------------------------------
# First put your files in data (README.txt there says what goes where) and fill in section 1
# of inception.yml.

x <- inception_report(folder)
x$left_out                             # what it left out, and why
browseURL(x$report)

# ---- 2. Your decisions and your words ---------------------------------------------------
# In inception.yml, say what to do about each rain gauge the report questions: shift_hours
# or leave_out, with a reason. Write your own text in inception_words.md.
# Then run part 1 again.

# ---- 3. Pass its settings to the model build --------------------------------------------
# With more than one river gauge, add gauge = "its name" to both lines.

use_inception(x)                       # shows what it would set, and changes nothing
use_inception(x, write = TRUE)         # sets it, and keeps any value you have set yourself

# ---- 4. Build the model -----------------------------------------------------------------
# Runs the rating, the rain, the checks and the calibration, and stops where you have to
# decide. Read the report it names, then run the line again to carry on.

run_catchment(folder)

# ---- Any time ---------------------------------------------------------------------------

reach.utils::catchment_status(folder)  # what has been run, and what is out of date
