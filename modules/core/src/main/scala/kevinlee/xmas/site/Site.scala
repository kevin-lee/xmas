package kevinlee.xmas.site

/** The facts of the site that both the page (`gen`) and the application (`web`) use. */
object Site {

  /** The title of each page that shows no gift. */
  val Title: String = "Send a Christmas message"

  /** The public address of the site. `static/public/CNAME` has the same host. */
  val Url: String = "https://xmas.kevinly.dev/"

  /** The id of the loading screen. The page has it from the start, and the application hides it. */
  val LoadingId: String = "loading"

  /** The parts of the picture with the Christmas tree on the loading screen and on the welcome screen. `loading.css` has
    * a place for each.
    */
  val SnowLayers: Int = 3
  val TreeLights: Int = 12

  /** The global variable of the page with the Measurement IDs of Google Analytics. The page sets it, and the application
    * reads it.
    */
  val MeasurementIds: String = "measurementIds"
}
