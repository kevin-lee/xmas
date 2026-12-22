# Christmas message

A site to send a Christmas message in a gift box: https://xmas.kevinly.dev

1. The sender types the names (From and To), and selects how the message starts (`Dear Emma,` or `Emma,`). The name in To is optional. Without it, the message starts with `Merry Christmas` and the gift box says `For you`.
2. The site shows a link and its QR code.
3. The sender can look at the gift first, and `Back to the link` shows the link again.
4. The link opens a living room at Christmas night. A click on the gift box with the name of the receiver opens it. The letters come out, float in the air and make the message. Another click puts the message back.
5. `Send your own message` on the gift page opens the form, so that the receiver can send a message too.

The music starts when the link opens. When the browser blocks sound, a welcome screen with an `Enter` button shows first, and the click on it starts the music.

There is no backend. The names are in the part of the link after `#`, which the browser does not send to the server. Anyone who has the link can read the names.

## Build

You need Java 21, sbt and Node.js 24.

| Task | Command |
|---|---|
| Install the npm packages | `npm install` |
| Start the site for development | `npm run dev` |
| Run the tests | `sbt test` |
| Format and lint | `sbt scalafixAll`, then `sbt scalafmtAll` |
| Build the site into `dist/` | `npm run build` |

Vite starts its own sbt. If an sbt server of this project already runs, stop it first with `sbt --client shutdown`.

## Code

- `modules/core` is the pure logic: the names, the link, the layout of the message, the way of each letter and the places in the room. Its tests run on the JVM and in Node.js.
- `modules/web` is the site: `app` has the state and the decisions (Tyrian), `view` has the pages, and `three` has the 3D room (three.js).
- The room comes from the Christmas Living Room of [Kevin's Coding Atelier](https://github.com/kevin-lee/kevins-coding-atelier). It is a copy, so a change in one project does not change the other.

## Links that already exist

People keep the links that they received. `RouteSpec` has examples of links, and each change must keep them readable.

## Deploy

A push to `main` starts `.github/workflows/deploy.yml`, which builds the site and publishes it to the `gh-pages` branch. `static/public/CNAME` has the address of the site.
