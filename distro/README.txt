Steps:

 * Select the version of Rhombus to release in a fresh checkout

 * Update "rhombus-site.rhm" to list the three most Racket releases

 * Run

     racket distro/main.rhm \
            --version <racket-version> \
            --config </path/to/>rhombus-site.rkt

   This will take a couple of hours. The Racket version must be
   supplied --- it can be different from the one used to drive the
   release --- while the Rhombus version is inferred from the
   checkout.

 * Run

     racket distro/upload.rhm

   At that point, the Rhombus release is uploaded, but it is not
   designated as the current release (for a catalog redirect) and not
   linked by web pages. Most of the release is uploaded to S3, while
   the installers are uploaded to R2, and install redirections on S3
   point to R2.

   Go to

     https://download.rhombus-lang.org/releases/<rhombus-version>/

   to check.

 * Run

     racket distro/upload.rhm --current

   to adjust the catalog link.

 * Update rhombus-lang.org:

     - adjust "private/version.rhm" in that repo
     - copy site's "installers.json" to "version/<rhombus-version>.json"

