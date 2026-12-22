package kevinlee.xmas.three

/** The shader programs of the render passes of the room (issue 119). They come from
  * the mock-up `xr-cine.js`. The pure functions `ChristmasGrade.graded` and `MoonShaft.windowPoint`
  * do the same steps as these programs, so that tests can check the steps.
  */
private[three] object ChristmasShaders {

  /** A triangle that covers the picture. */
  val QuadVertex: String =
    "varying vec2 vUv; void main(){ vUv = uv; gl_Position = vec4(position.xy, 0.0, 1.0); }"

  /** The scene picture with the contact shadows, the haze and the moonlight shafts. All 3 need the
    * depth of each pixel.
    *
    *  - The contact shadows are weaker on a bright pixel, so that lights and glows keep their strength.
    *  - The haze grows with the distance. It is warm in the house and cold outside the north window.
    *  - For the shafts the program goes along the line of sight in 26 steps. At each step it looks
    *    back along the light of the moon to the window, and adds light when a pane is there.
    */
  val Air: String = List(
    "uniform sampler2D tDiffuse; uniform sampler2D tDepth; uniform sampler2D tMask; uniform sampler2D tAO; uniform float uAO;",
    "uniform mat4 uProjInv; uniform mat4 uCamWorld; uniform vec3 uCamPos; uniform vec3 uLight;",
    "uniform vec4 uWin; uniform float uHaze; uniform float uShaft; uniform vec3 uWarm; uniform vec3 uCold; uniform vec3 uMoon;",
    "varying vec2 vUv;",
    "float ign(vec2 p){ return fract(52.9829189 * fract(dot(p, vec2(0.06711056, 0.00583715)))); }",
    "void main(){",
    "  vec4 col = texture2D(tDiffuse, vUv);",
    "  if (uAO > 0.0) { float lum = dot(col.rgb, vec3(0.2126, 0.7152, 0.0722)); col.rgb *= mix(1.0, texture2D(tAO, vUv).r, uAO * (1.0 - smoothstep(0.7, 2.2, lum))); }",
    "  if (uHaze > 0.0 || uShaft > 0.0) {",
    "    float d = texture2D(tDepth, vUv).x;",
    "    vec4 v = uProjInv * vec4(vUv * 2.0 - 1.0, d * 2.0 - 1.0, 1.0); v /= v.w;",
    "    vec3 w = (uCamWorld * v).xyz; float dist = length(v.xyz);",
    "    if (uHaze > 0.0) {",
    "      float a = 1.0 - exp(-uHaze * min(dist, 16.0));",
    "      vec3 hc = mix(uWarm, uCold, smoothstep(uWin.w + 1.2, uWin.w - 0.6, w.z));",
    "      col.rgb = mix(col.rgb, hc, a);",
    "    }",
    "    if (uShaft > 0.0) {",
    "      vec3 rd = (w - uCamPos) / max(dist, 0.0001); float tmax = min(dist, 11.0), acc = 0.0, jit = ign(gl_FragCoord.xy);",
    "      for (int i = 0; i < 26; i++) {",
    "        float t = tmax * (float(i) + jit) / 26.0; vec3 p = uCamPos + rd * t;",
    "        float s = (p.z - uWin.w) / uLight.z;",
    "        if (s > 0.0 && p.y > 0.0) {",
    "          vec3 q = p - uLight * s;",
    "          vec2 m = vec2((q.x + uWin.x) / (2.0 * uWin.x), (q.y - uWin.y) / (uWin.z - uWin.y));",
    "          if (m.x > 0.0 && m.x < 1.0 && m.y > 0.0 && m.y < 1.0) acc += texture2D(tMask, m).r * exp(-s * 0.22);",
    "        }",
    "      }",
    "      col.rgb += uMoon * acc * (tmax / 26.0) * uShaft;",
    "    }",
    "  }",
    "  gl_FragColor = col;",
    "}",
  ).mkString("\n")

  val FinalVertex: String =
    "precision highp float; attribute vec3 position; attribute vec2 uv; varying vec2 vUv; void main(){ vUv = uv; gl_Position = vec4(position.xy, 0.0, 1.0); }"

  /** The last pass: the colour fringe, the Neutral tone mapping and sRGB as `OutputPass` of three.js,
    * then the colour grade, the vignette and the grain.
    */
  val Final: String = List(
    "precision highp float;",
    "uniform sampler2D tDiffuse; uniform float uTime; uniform float uPx;",
    "uniform vec3 uShadowTint; uniform vec3 uHighTint; uniform float uContrast; uniform float uSat; uniform float uLift;",
    "uniform float uVignette; uniform float uGrain; uniform float uFringe;",
    "#include <tonemapping_pars_fragment>",
    "#include <colorspace_pars_fragment>",
    "varying vec2 vUv;",
    "float hash(vec2 p){ vec3 p3 = fract(vec3(p.xyx) * 0.1031); p3 += dot(p3, p3.yzx + 33.33); return fract((p3.x + p3.y) * p3.z); }",
    "void main(){",
    "  vec2 d = vUv - 0.5; float k = uFringe * dot(d, d);",
    "  vec3 col = vec3(texture2D(tDiffuse, vUv + d * k).r, texture2D(tDiffuse, vUv).g, texture2D(tDiffuse, vUv - d * k).b);",
    "  gl_FragColor = vec4(NeutralToneMapping(col), 1.0);",
    "  gl_FragColor = sRGBTransferOETF(gl_FragColor);",
    "  col = gl_FragColor.rgb;",
    "  float l = dot(col, vec3(0.2126, 0.7152, 0.0722));",
    "  vec3 g = col + uShadowTint * (1.0 - smoothstep(0.0, 0.45, l));",
    "  g *= mix(vec3(1.0), uHighTint, smoothstep(0.3, 0.95, l));",
    "  g = clamp(g, 0.0, 1.0); g = mix(g, g * g * (3.0 - 2.0 * g), uContrast);",
    "  g = mix(vec3(dot(g, vec3(0.2126, 0.7152, 0.0722))), g, uSat);",
    "  col = clamp(g * (1.0 - uLift) + uLift, 0.0, 1.0);",
    "  col *= 1.0 - uVignette * smoothstep(0.28, 0.82, length(d));",
    "  col += (hash(floor(gl_FragCoord.xy / uPx) + fract(uTime * 7.3) * vec2(113.1, 71.7)) - 0.5) * uGrain * (1.0 - 0.55 * l);",
    "  gl_FragColor = vec4(col, 1.0);",
    "}",
  ).mkString("\n")

  /** The lines that give the material of a floor the mirror picture. They go in front of the last
    * lines of the program of a standard material. A rough place gets a soft picture, and the floor
    * shows more of the picture when the eye looks along it.
    */
  val Gloss: String = List(
    "if (uReflK > 0.0) {",
    "  vec2 ruv = vRefl.xy / vRefl.w + (normal - normalize(vNormal)).xy * 0.35;",
    "  float rgh = clamp(roughnessFactor, 0.0, 1.0), lod = rgh * 6.5;",
    "  vec2 px = vec2(0.0035, 0.006) * (0.4 + rgh * 3.0);",
    "  vec3 rc = textureLod(tRefl, ruv, lod).rgb * 0.36 + textureLod(tRefl, ruv + px * vec2(1.0, 0.4), lod).rgb * 0.16 + textureLod(tRefl, ruv + px * vec2(-1.0, 0.3), lod).rgb * 0.16",
    "    + textureLod(tRefl, ruv + px * vec2(0.3, 1.0), lod).rgb * 0.16 + textureLod(tRefl, ruv + px * vec2(-0.2, -1.0), lod).rgb * 0.16;",
    "  float ndv = saturate(dot(normal, normalize(vViewPosition)));",
    "  outgoingLight += rc * (0.07 + 0.93 * pow(1.0 - ndv, 4.0)) * uReflK * (1.0 - rgh * 0.7);",
    "}",
  ).mkString("\n")

  val GlossVertexHead: String   = "#include <common>\nuniform mat4 uReflM; varying vec4 vRefl;"
  val GlossVertexBody: String   = "#include <project_vertex>\nvRefl = uReflM * modelMatrix * vec4(transformed, 1.0);"
  val GlossFragmentHead: String =
    "#include <common>\nuniform sampler2D tRefl; uniform float uReflK; varying vec4 vRefl;"

  private val Noise: String =
    "float hash(vec2 p){ return fract(sin(dot(p, vec2(127.1, 311.7))) * 43758.5453); }" +
      "float noise(vec2 p){ vec2 i = floor(p), f = fract(p); f = f * f * (3.0 - 2.0 * f); return mix(mix(hash(i), hash(i + vec2(1.0, 0.0)), f.x), mix(hash(i + vec2(0.0, 1.0)), hash(i + vec2(1.0, 1.0)), f.x), f.y); }" +
      "float fbm(vec2 p){ float v = 0.0, a = 0.5; for (int i = 0; i < 4; i++) { v += a * noise(p); p *= 2.03; a *= 0.5; } return v; }"

  val FlameVertex: String =
    "varying vec2 vUv; void main(){ vUv = uv; gl_Position = projectionMatrix * modelViewMatrix * vec4(position, 1.0); }"

  /** One tongue of flame: it leans from side to side, its tip breaks off, and its core is almost white. */
  val Flame: String =
    "varying vec2 vUv; uniform float uTime, uSeed, uK;" + Noise +
      "void main(){ float t = uTime, y = vUv.y / (0.72 + 0.28 * fbm(vec2(uSeed * 3.1, t * 2.1)));" +
      "float lean = (fbm(vec2(uSeed, t * 0.9 + vUv.y * 1.4)) - 0.5) * 0.7 * vUv.y; float x = (vUv.x - 0.5) * 2.0 + lean;" +
      "float n = fbm(vec2(x * 2.2 + uSeed, y * 2.6 - t * 2.0)), n2 = fbm(vec2(x * 5.5 - uSeed * 1.7, y * 6.0 - t * 3.4));" +
      "float field = (1.0 - y) - abs(x) * (0.85 + y * 1.5) + (n - 0.5) * 0.95 * (0.25 + y) + (n2 - 0.5) * 0.4;" +
      "float a = smoothstep(0.0, 0.3, field) * smoothstep(0.0, 0.07, vUv.y);" +
      "vec3 col = mix(vec3(0.85, 0.1, 0.01), vec3(1.0, 0.42, 0.05), smoothstep(0.0, 0.28, field));" +
      "col = mix(col, vec3(1.0, 0.8, 0.34), smoothstep(0.24, 0.62, field)); col = mix(col, vec3(1.0, 0.96, 0.8), smoothstep(0.62, 1.0, field));" +
      "gl_FragColor = vec4(col * a * uK, a); }"

  /** A spark starts in the embers, rises with a curl and goes out. Most sparks go up the chimney,
    * and a spark in 6 jumps out to the hearth.
    */
  val SparkVertex: String =
    "attribute vec4 aSeed; uniform float uTime, uScale; varying float vLife;" +
      "void main(){ float life = fract(uTime * aSeed.y * 0.5 + aSeed.x); vLife = life;" +
      "float out6 = step(0.84, aSeed.w); float rise = life * (0.75 + aSeed.w * 0.5) * (1.0 - out6 * 0.55);" +
      "vec3 p = position + vec3(-out6 * life * 0.5 + sin(life * 7.0 + aSeed.z) * 0.035, rise - out6 * life * life * 0.5, cos(life * 5.0 + aSeed.z * 2.0) * 0.06 * (1.0 + out6));" +
      "vec4 mv = modelViewMatrix * vec4(p, 1.0); gl_PointSize = max(1.2, (0.011 + aSeed.x * 0.009) * (1.0 - life * 0.6) * uScale / (-mv.z)); gl_Position = projectionMatrix * mv; }"

  val Spark: String =
    "uniform float uK; varying float vLife; void main(){ float r = length(gl_PointCoord - 0.5) * 2.0; float a = smoothstep(1.0, 0.1, r) * (1.0 - vLife) * (1.0 - vLife);" +
      "gl_FragColor = vec4(mix(vec3(1.0, 0.86, 0.5), vec3(1.0, 0.3, 0.05), vLife) * a * uK * 5.0, 1.0); }"

  /** The burst of sparks of a log that comes down on the fire (issue 126). `uAge` is the time since
    * the log came down, in seconds. Each spark flies up and out from `uOrigin` and falls a little.
    * `aSeed` has its direction, its speed, how far it flies out, and its size. Before the log comes
    * down, and after the life of a spark, the spark is out of the picture.
    */
  val BurstVertex: String =
    "attribute vec4 aSeed; uniform float uAge, uScale; uniform vec3 uOrigin; varying float vLife;" +
      "void main(){ float span = 0.6 + aSeed.y * 1.0; float life = clamp(uAge / span, 0.0, 1.0); vLife = life;" +
      "float a = aSeed.x * 6.2832; float wide = 0.2 + aSeed.z * 0.55; float t = life * span;" +
      "vec3 v = vec3(-abs(cos(a)) * wide * 0.9, 0.8 + aSeed.w * 1.2, sin(a) * wide);" +
      "vec3 p = uOrigin + position + v * t * 0.55 + vec3(0.0, -0.55 * t * t, 0.0);" +
      "vec4 mv = modelViewMatrix * vec4(p, 1.0); gl_PointSize = max(1.2, (0.012 + aSeed.w * 0.014) * (1.0 - life * 0.5) * uScale / (-mv.z));" +
      "gl_Position = (uAge < 0.0 || life >= 1.0) ? vec4(2.0, 2.0, 2.0, 1.0) : projectionMatrix * mv; }"

  /** The snow that falls outside the window (issue 122): the place and the size of each flake.
    *
    *  - `position` has the x and the z of the flake at the start. Its y is how far the flake has
    *    fallen at the start. `aSeed` has the phase of its drift, and the factors of its speed, its
    *    size and its brightness.
    *  - A flake falls from `uTop` through `uHeight`, and then it starts at the top again.
    *  - The wind moves it to the east in gusts, and it comes in again at the west side of the space.
    *  - A flake that is smaller than a pixel gets paler, not smaller, so that far flakes do not flicker.
    */
  val SnowVertex: String = List(
    "uniform float uTime; uniform float uSize; uniform float uSpeed; uniform float uWind; uniform float uScale;",
    "uniform float uTop; uniform float uHeight; uniform float uWest; uniform float uWidth;",
    "attribute vec4 aSeed;",
    "varying float vAlpha; varying vec3 vPlace;",
    "void main(){",
    "  vec3 p = position;",
    "  p.y = uTop - mod(position.y + uTime * uSpeed * aSeed.y, uHeight);",
    "  float gust = uWind * (uTime + 1.7 * sin(uTime * 0.31 + position.z * 0.35));",
    "  p.x = uWest + mod(position.x - uWest + gust * (0.75 + 0.25 * aSeed.y) + sin(uTime * 0.6 + aSeed.x) * 0.25, uWidth);",
    "  p.z += cos(uTime * 0.45 + aSeed.x) * 0.15;",
    "  vec4 mv = modelViewMatrix * vec4(p, 1.0);",
    "  gl_Position = projectionMatrix * mv;",
    "  float px = uSize * aSeed.z * uScale / -mv.z;",
    "  vAlpha = aSeed.w * clamp(px / 1.8, 0.2, 1.0);",
    "  gl_PointSize = max(px, 1.8);",
    "  vPlace = p;",
    "}",
  ).mkString("\n")

  /** The colour of a flake: the colour of the night sky, and the warm light of each street lamp
    * that is near.
    */
  val SnowFragment: String = List(
    "uniform sampler2D uMap; uniform vec3 uColor; uniform vec3 uLamps[3]; uniform vec3 uLampColor;",
    "varying float vAlpha; varying vec3 vPlace;",
    "void main(){",
    "  float a = texture2D(uMap, gl_PointCoord).a * vAlpha;",
    "  if (a < 0.03) discard;",
    "  float warm = 0.0;",
    "  for (int i = 0; i < 3; i++) { vec3 d = vPlace - uLamps[i]; warm += 1.0 / (1.0 + dot(d, d) * 0.5); }",
    "  gl_FragColor = vec4(uColor + uLampColor * warm, a);",
    "}",
  ).mkString("\n")
}
