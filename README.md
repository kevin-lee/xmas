# Christmas message

A site to send a Christmas message in a gift box: https://xmas.kevinly.dev

1. The sender types the names (From and To), and selects how the message starts (`Dear Emma,` or `Emma,`). The name in To is optional. Without it, the message starts with `Merry Christmas` and the gift box says `For you`. Enter moves to the next input, and it submits the form only in the last one.
2. The site shows a link and its QR code.
3. The sender can look at the gift first, and `Back to the link` shows the link again.
4. The link opens a living room at Christmas night. A click on the gift box with the name of the receiver opens it. The letters come out, float in the air and make the message. Another click puts the message back.
5. `Send your own message` on the gift page opens the form, so that the receiver can send a message too.

The `Built with Scala` badge on the form and on the page with the link, and the Scala logo on the gift page, open a pop-up with the languages, the libraries, the tools and the fonts that build the site. The list is in `BuiltWith.scala`. When the project gets a new library, add it there.

The music starts when the link opens. When the browser blocks sound, a welcome screen with an `Enter` button shows first, and the click on it starts the music.

There is no backend. The names are in the part of the link after `#`, which the browser does not send to the server. Anyone who has the link can read the names. The site can use Google Analytics, and the site never gives it the names (see [Google Analytics](#google-analytics)).

## Build

You need Java 21, sbt and Node.js 24.

| Task | Command |
|---|---|
| Install the npm packages | `npm install` |
| Start the site for development | `npm run dev` |
| Run the tests | `sbt test` |
| Format and lint | `sbt scalafixAll`, then `sbt scalafmtAll` |
| Build the site into `dist/` | `npm run build` |

`npm run dev` and `npm run build` first run `sbt gen/run`, which writes `index.html`. Do not edit that file, edit `IndexHtml.scala`.

Vite starts its own sbt. If an sbt server of this project already runs, stop it first with `sbt --client shutdown`.

## Code

- `modules/core` is the pure logic: the names, the link, the layout of the message, the way of each letter and the places in the room. Its tests run on the JVM and in Node.js.
- `modules/web` is the site: `app` has the state and the decisions (Tyrian), `view` has the pages, and `three` has the 3D room (three.js).
- `modules/gen` writes `index.html` on the JVM.
- The room comes from the Christmas Living Room of [Kevin's Coding Atelier](https://github.com/kevin-lee/kevins-coding-atelier). It is a copy, so a change in one project does not change the other.

## Links that already exist

People keep the links that they received. `RouteSpec` has examples of links, and each change must keep them readable.

## Deploy

A pull request starts `.github/workflows/ci.yml`, which checks the format, runs the tests and builds the site.

A push to `main` starts `.github/workflows/deploy.yml`, which builds the site and publishes it to the `gh-pages` branch. `static/public/CNAME` has the address of the site.

To check another branch before its merge, start the same workflow by hand: `gh workflow run deploy.yml --ref <branch>`. It publishes that branch to the public site until the next deploy. GitHub allows a manual start only when `deploy.yml` is also on `main`.

### Google Analytics

The site uses Google Analytics 4 (GA4) when the repository has the Actions secret `GA_TRACKING_ID`. The value is one GA4 Measurement ID, for example `G-ABC123`, or more IDs separated by commas. `deploy.yml` gives it to `sbt gen/run`, which adds the Google tag to `index.html`. With no secret, and in a local build, `index.html` has no Google tag. A value that is not a Measurement ID stops the build.

The address and the title of a gift have the names of people, so the site does not send them. The Google tag has `send_page_view: false`, and the web app sends each page view itself with a fixed address and title (`TrackedPage`):

| Page | Address | Title |
|---|---|---|
| The form | `/` | Send a Christmas message |
| The link and the QR code | `/share` | Share the link |
| The gift | `/gift` | A gift |
| The form, after a link that nobody can read | `/broken-link` | A broken link |

These addresses are only for the reports. No such pages are on the site.

The Google tag also sends events by itself, for example a scroll. With some GA4 properties, it also sends a first page view for `/` when it starts, and `send_page_view: false` does not stop it. That page view has the title of the browser tab, so **the tab title must not have a name until the Google tag of each ID is ready**. Until then, the tab of a gift says "A Xmas message for you". After that, it says for example "A Xmas message for Emma", and Google still gets only the titles above. The web app asks each ID with the command `get` to know that. When something blocks the Google tag, the tab keeps "A Xmas message for you". `UpdateSpec` and `BrowserSpec` check this.

In the GA4 data stream, turn off Enhanced measurement, Page views, "Page changes based on browser history events", because the web app already sends each move to another page.

To try it locally: `GA_TRACKING_ID=G-ABC123 npm run dev`.
