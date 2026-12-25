# Christmas message

A site to send a Christmas message in a gift box: https://xmas.kevinly.dev

1. The sender types the names (From and To), selects the language of the message, and selects how the message starts (for example `Dear Emma,` or `Emma,`). For a gift with no name, the sender selects `Send without a name`. Then the message starts with `Merry Christmas` and the gift box says `For you`. Enter moves to the next input and at the end to the button `Wrap the gift`, and it submits the form only there. On the button with the language, Enter opens the pop-up, and the choice of a language moves to the next input.
2. The site shows a link and its QR code.
3. The sender can look at the gift first, and `Back to the link` shows the link again.
4. The link opens a living room at Christmas night. A click on the gift box with the name of the receiver opens it. The letters come out, float in the air and make the message. Another click puts the message back.
5. `Send your own message` on the gift page opens the form, so that the receiver can send a message too.

The `Built with Scala` badge on the form and on the page with the link, and the Scala logo on the gift page, open a pop-up with the languages, the libraries, the tools and the fonts that build the site, and a link to this repository. The list is in `BuiltWith.scala`. When the project gets a new library, add it there, and add its text to `libraries` in the language files. Its logo goes into `static/public/assets/logos`, into `StackLogo`, and into `sources.txt` in the same folder. `StackLogosSpec` checks the files.

The music starts when the link opens. When the browser blocks sound, a welcome screen with an `Enter` button shows first, and the click on it starts the music.

There is no backend. The names are in the link, so anyone who has the link can read them. In the normal link, they are after `#`, and the browser does not send that part to the web host (GitHub Pages). The link for LinkedIn and Discord sends them to the web host (see [The 2 links of a gift](#the-2-links-of-a-gift)). The site can use Google Analytics, and it does not send the names there (see [Google Analytics](#google-analytics)).

## Languages

The site is in English and Korean, and a message can be in 70 languages. The site uses the language of the browser, or English when it does not have that language. The list of languages on the page changes it, and the browser keeps the choice. The link has the language of the message, so a receiver who changes the language of the site sees the same message. The preview of a link in a message app is always in English, because the app cannot see the part of the link after `#`.

In a new form, the message has the language of the site and changes with it. After the sender chooses a language for the message, only the sender changes it.

The button `Language of the message` opens a pop-up with a search. The languages are in the alphabetical order of their English names. It finds a part of the name in the language itself, of the English name, of the name in the language of the site, and of the language code. Upper case and accents do not matter, so `turkce` finds `Türkçe`. The names in the language of the site come from the browser (`Intl.DisplayNames`). When the browser does not know a name, the pop-up shows the English name.

Each language is one file in the folder `i18n`, and the name of the file is the language code, for example `ko.json`. The build checks the files and writes the Scala code of the languages (`modules/languages`). An error in a file stops the build and tells the place of the error.

| Field | What it is |
|---|---|
| `message` | The texts of the message. `greetings` has the ways to start it. The first one is the default, and the last one is only the name and has the id `name`. |
| `giftTag` | The texts on the tag of the gift box. `above` can be empty. |
| `site` | The texts of the site. A language with no `site` can be chosen for a message, but not for the site. |
| `englishName` | The English name of the language. The search finds it. |
| `use`, `backTranslation`, `confidence`, `notes` | Notes for the people who edit the file. The site does not use them. |

`en.json` is the model. Each other file must have the same texts with the same placeholders, such as `{name}`. Only the greetings can be different.

An AI agent wrote the texts of most languages. The field `confidence` tells how sure it was. A native speaker did not check them.

In a language with no spaces between the words, `christmas`, `newYear`, `wish` and `closing` have a `|` at each place where a line can break. The reader does not see it.

`MessageFont` chooses the fonts of a message:

| Letters | Font |
|---|---|
| Basic Latin | Gochi Hand |
| Other Latin, Cyrillic, Greek | Playpen Sans, also for the basic Latin letters of the same message |
| Korean | Gaegu |
| Thai | Playpen Sans Thai |
| Devanagari (Hindi, Marathi, Nepali) | Playpen Sans Deva |
| Arabic (also Persian, Urdu, Punjabi in Shahmukhi) | Playpen Sans Arabic |
| Hebrew | Playpen Sans Hebrew |
| Tamil | Kavivanar |
| Telugu | Lakki Reddy |
| Malayalam | Chilanka |
| Japanese | Klee One |
| Chinese | LXGW WenKai TC, with the comma and the full stop of Klee One for China |
| Georgian, Armenian, Lao, Khmer, Bengali, Kannada, Gujarati, Gurmukhi, Sinhala | Noto Serif |
| Burmese | Padauk |

The fonts for Japanese and Chinese are large, so `FontService` loads their style sheets only when a message needs them. All fonts are under the SIL Open Font License. It needs the copyright notices and the license next to the fonts, so they are in `static/public/assets/font-licenses.txt`. When the site gets a new font, add its notice there.

The style sheets of the packages with 1 script do not tell the browser which letters a font has, so the browser can load a font that a message does not need. `font-scripts.css` tells it for each font of 1 script, and for the 6 files of Playpen Sans. The parts of Unicode of a script must be the same as in `MessageFont`, and `FontStylesSpec` compares them. Each letter is in only 1 file of Playpen Sans, because the page loads each file whose range has the letter. The marks `।` and `॥` come from Noto Serif Gurmukhi in each language.

The message flies in pieces, and `LetterPieces` makes them. In most languages a piece is 1 letter. In the South Asian scripts, joined letters are 1 piece. In Devanagari, Bengali and Gurmukhi, a whole word is 1 piece, because a line above the letters goes through it. In Arabic, a piece ends after a letter that does not join the next one.

`ReadingOrder` puts the pieces of a line in the right order, also when a line has 2 directions, for example an Arabic greeting with the name `Emma`. It has the rules of Unicode for this (UAX 9), and `ReadingOrderJavaSpec` compares it with Java. The direction of a language comes from the first letter of its `nativeName`. In a language from right to left, the greeting is on the right and the signature is on the left.

To add a language, add its file. The code does not change when these fonts have its letters.

Do not change or remove the code of a language or the `id` of a greeting. The links that people already have use them.

## Build

You need Java 21, sbt and Node.js 24.

| Task | Command |
|---|---|
| Install the npm packages | `npm ci` |
| Start the site for development | `npm run dev` |
| Run the tests | `sbt test` |
| Format and lint | `sbt scalafixAll`, then `sbt scalafmtAll` |
| Build the site into `dist/` | `npm run build` |

`npm run dev` and `npm run build` first run `sbt gen/run`, which writes `index.html` and `gift.html`. Do not edit these files, edit `IndexHtml.scala`.

Vite starts its own sbt. If an sbt server of this project already runs, stop it first with `sbt --client shutdown`.

`npm ci` installs the versions in `package-lock.json`, and the workflows use it too. After a change of the packages in `package.json`, run `npm install` and commit both files.

## Code

- `modules/core` is the pure logic: the names, the link, the layout of the message, the way of each letter and the places in the room. Its tests run on the JVM and in Node.js.
- `modules/languages` checks the files in `i18n` and writes the Scala code of the languages for `core`.
- `modules/web` is the site: `app` has the state and the decisions (Tyrian), `view` has the pages, and `three` has the 3D room (three.js).
- `modules/gen` writes `index.html` and `gift.html` on the JVM.
- The room comes from the Christmas Living Room of [Kevin's Coding Atelier](https://kevinly.dev). It is a copy, so a change in one project does not change the other.

## Links that already exist

People keep the links that they received. `RouteSpec` has examples of links, and each change must keep them readable.

## The 2 links of a gift

| Link | Address | The web host gets the names |
|---|---|---|
| The green button `Copy link`, also the QR code and `Share` | `/#/m/<code>` | No |
| The small text `Copy link` after `Only for LinkedIn or Discord`, at the end of the card | `/gift?m=<code>` | Yes |

With the link of the site, the preview in LinkedIn and Discord opens the first page and not the gift ([#36](https://github.com/kevin-lee/xmas/issues/36)). So the page with the link has a button that copies another link for these apps.

An app does not run the script of the page, and `og:url` in `index.html` has the address of the first page. So the other link opens `gift.html`, which is `index.html` with no `og:url`. It also asks search engines not to list it, and it moves the query after `#` before the Google tag loads, because that tag sends the address of the page with its query (see [Google Analytics](#google-analytics)).

`LinkCode` makes the code in the query. A Base64 decoder cannot read it, but it is not encryption, because this repository has the code that reads it.

People can also have links to `/gift#/m/<code>` from an earlier test. `GiftAddressSpec` checks that they still open.

## Preview of a shared link

A message app shows `static/public/assets/link-preview.jpg` for each link to the site. It is a capture of the room with a headline, 1200 x 630 pixels. It is the same for each link, because the site is only files and cannot make a picture for each gift. The build does not make it, so when the look of the room changes, capture it again. `IndexHtml.SocialPicture` has its place, its size and its description, and `IndexHtmlSpec` checks the file.

Apps keep a preview that they already loaded. To make them load a new picture, give the file a new name.

## Deploy

A pull request starts `.github/workflows/ci.yml`, which checks the format, runs the tests and builds the site.

A push to `main` starts `.github/workflows/deploy.yml`, which builds the site and publishes it to the `gh-pages` branch. The token that can write to the repository does not stay on disk while npm and the build run. Only the publish step has it in its environment (`GITHUB_TOKEN`). `static/public/CNAME` has the address of the site.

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

The Google tag runs in the page, so it can read the whole address, also the part after `#`. What it sends depends on the event:

- The address of the page has its query, but not the part after `#`. A `page_location` for all events does not stop this, because the first page view ignores it. So no address may have a name in the query while the Google tag runs. `gift.html` moves its query after `#` first, and `index.html` does the same when the query has a gift.
- The address of a form or of a link has the part after `#` too. When a form has no `action`, its address is the address of the page. After a link that nobody can read, that address still has the names, and the event `form_start` sent them. So the form has `action="./"`, and no form and no link on the site may have the address of a gift. `PageViewSpec` checks the form.

In the GA4 data stream, turn off Enhanced measurement, Page views, "Page changes based on browser history events", because the web app already sends each move to another page.

To try it locally: `GA_TRACKING_ID=G-ABC123 npm run dev`.

## License

The code is under the [MIT License](LICENSE). These parts are not under it:

- The music in `static/public/assets/audio`.
- The logos in `static/public/assets/logos` and `static/public/assets/scala-logo.svg`. They belong to their owners, and the site uses them only to name the projects. `sources.txt` in the folder of the logos tells where each one comes from.
- The fonts, which are under the SIL Open Font License. `static/public/assets/font-licenses.txt` has the notices.
