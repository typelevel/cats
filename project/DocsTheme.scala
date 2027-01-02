import laika.ast.Image
import laika.ast.InlineSVGIcon
import laika.ast.LengthUnit.em
import laika.ast.LengthUnit.px
import laika.ast.Path.Root
import laika.ast.Styles
import laika.helium.Helium
import laika.helium.config.*
import laika.theme.config.Color

object DocsTheme {
  val primary = Color.hex("3a1819")
  val secondary = Color.hex("a44c06")
  val primaryMedium = Color.hex("e4c7b7")
  val primaryLight = Color.hex("fcf3ee")
  val text = Color.hex("161616")
  val background = Color.hex("ffffff")
  val bgGradient = (Color.hex("3a1819"), Color.hex("47211b"))

  val syntaxBase = ColorQuintet(
    Color.hex("f8f8f8"), // background
    Color.hex("6f6f5f"), // comments
    Color.hex("333333"), // punctuation
    Color.hex("333333"), // identifiers
    Color.hex("333333") // unclassified
  )

  val syntaxWheel = ColorQuintet(
    Color.hex("999999"), // substitutions, annotations
    Color.hex("333333"), // keywords, escape sequences
    Color.hex("990000"), // declaration names
    Color.hex("007070"), // literals
    Color.hex("445588") // types
  )

  val apiIcon = InlineSVGIcon(
    """<svg class="svg-icon" width="100%" height="100%" viewBox="-2.234 0 16 16" version="1.1" xmlns="http://www.w3.org/2000/svg" aria-hidden="true">
      |  <!--
      |    Scaladoc logo from Scala 3 (https://github.com/scala/scala3)
      |    Copyright 2012-2026 EPFL
      |    Copyright 2012-2026 Lightbend, Inc. dba Akka
      |    Licensed under Apache 2.0 (https://www.apache.org/licenses/LICENSE-2.0)
      |    Changes: kept only the logo part, cut out the Scala logo, removed hidden shading
      |  -->
      |  <g class="svg-shape">
      |    <path fill-rule="evenodd" d="M11.5308 4.90971V15.0071C11.5308 15.2704 11.4262 15.523 11.24 15.7092C11.0538 15.8954 10.8013 16 10.538 16H0.981693C0.796702 16.0013 0.615271 15.9491 0.4592 15.8498C0.318358 15.761 0.202352 15.6379 0.122042 15.492C0.0417313 15.3462 -0.000258878 15.1823 1.20084e-06 15.0158V0.992875C1.20084e-06 0.729552 0.104606 0.477014 0.290804 0.290816C0.477001 0.104618 0.729539 1.33479e-05 0.992863 1.33479e-05H6.63728C6.68899 -0.000456014 6.74005 0.0114593 6.78621 0.0347633L6.80358 0.0422095L6.82592 0.0546201C6.84079 0.0622531 6.85457 0.0718547 6.86688 0.0831653L11.4589 4.67515C11.4787 4.69916 11.495 4.72591 11.5073 4.75458C11.5261 4.80403 11.5341 4.85691 11.5308 4.90971ZM1.86908 7.37446V10.3059C1.86908 10.0577 9.68786 9.5724 9.68786 8.35118V5.41479C9.68786 6.63601 1.86908 7.12376 1.86908 7.36825M9.68414 3.93054V4.43814C9.68414 5.65936 1.86536 6.14834 1.86536 6.39035V3.46141C1.86536 3.28642 5.8579 2.98732 8.13528 2.38416L9.68414 3.93054ZM1.86908 11.2765V14.2067C1.86908 13.9584 9.68786 13.4744 9.68786 12.2532V9.32178C9.68786 10.543 1.86908 11.032 1.86908 11.2765Z"/>
      |    <path d="M11.5309 4.9097V5.68538C11.5289 5.49046 11.4506 5.30408 11.3128 5.16624C11.175 5.02841 10.9886 4.95012 10.7937 4.94818H6.94631C6.89383 4.94496 6.84256 4.93108 6.79562 4.9074C6.74868 4.88371 6.70705 4.85071 6.67328 4.81042C6.63578 4.76439 6.6102 4.70983 6.59881 4.65156C6.59258 4.62513 6.58967 4.59804 6.59013 4.57089V0.744651C6.59013 0.54823 6.51253 0.35976 6.37422 0.220289C6.23591 0.080818 6.0481 0.00164237 5.85168 5.52132e-06H6.62736C6.67984 -0.000294065 6.73167 0.0116018 6.77877 0.0347555L6.79614 0.0422017L6.81848 0.0546123C6.83335 0.0622453 6.84713 0.0718469 6.85944 0.0831574L11.4514 4.67514C11.4713 4.69915 11.4876 4.7259 11.4998 4.75457C11.5212 4.80346 11.5317 4.85637 11.5309 4.9097Z"/>
      |  </g>
      |</svg>""".stripMargin,
    Some("Scaladoc"),
    Styles("scaladoc")
  )

  val gitHubIcon = InlineSVGIcon(
    """<svg class="svg-icon" width="100%" height="100%" viewBox="0 0 16 16" version="1.1" xmlns="http://www.w3.org/2000/svg" aria-hidden="true">
      |  <!--
      |    Bootstrap Icons (https://icons.getbootstrap.com/)
      |    Copyright 2019-2024 The Bootstrap Authors
      |    Licensed under MIT (https://github.com/twbs/icons/blob/main/LICENSE)
      |  -->
      |  <g class="svg-shape">
      |    <path d="M8 0C3.58 0 0 3.58 0 8c0 3.54 2.29 6.53 5.47 7.59.4.07.55-.17.55-.38 0-.19-.01-.82-.01-1.49-2.01.37-2.53-.49-2.69-.94-.09-.23-.48-.94-.82-1.13-.28-.15-.68-.52-.01-.53.63-.01 1.08.58 1.23.82.72 1.21 1.87.87 2.33.66.07-.52.28-.87.51-1.07-1.78-.2-3.64-.89-3.64-3.95 0-.87.31-1.59.82-2.15-.08-.2-.36-1.02.08-2.12 0 0 .67-.21 2.2.82.64-.18 1.32-.27 2-.27s1.36.09 2 .27c1.53-1.04 2.2-.82 2.2-.82.44 1.1.16 1.92.08 2.12.51.56.82 1.27.82 2.15 0 3.07-1.87 3.75-3.65 3.95.29.25.54.73.54 1.48 0 1.07-.01 1.93-.01 2.2 0 .21.15.46.55.38A8.01 8.01 0 0 0 16 8c0-4.42-3.58-8-8-8"/>
      |  </g>
      |</svg>""".stripMargin,
    Some("GitHub"),
    Styles("github")
  )

  val discordIcon = InlineSVGIcon(
    """<svg class="svg-icon" width="100%" height="100%" viewBox="0 0 16 16" version="1.1" xmlns="http://www.w3.org/2000/svg" aria-hidden="true">
      |  <!--
      |    Bootstrap Icons (https://icons.getbootstrap.com/)
      |    Copyright 2019-2024 The Bootstrap Authors
      |    Licensed under MIT (https://github.com/twbs/icons/blob/main/LICENSE)
      |  -->
      |  <g class="svg-shape">
      |    <path d="M13.545 2.907a13.2 13.2 0 0 0-3.257-1.011.05.05 0 0 0-.052.025c-.141.25-.297.577-.406.833a12.2 12.2 0 0 0-3.658 0 8 8 0 0 0-.412-.833.05.05 0 0 0-.052-.025c-1.125.194-2.22.534-3.257 1.011a.04.04 0 0 0-.021.018C.356 6.024-.213 9.047.066 12.032q.003.022.021.037a13.3 13.3 0 0 0 3.995 2.02.05.05 0 0 0 .056-.019q.463-.63.818-1.329a.05.05 0 0 0-.01-.059l-.018-.011a9 9 0 0 1-1.248-.595.05.05 0 0 1-.02-.066l.015-.019q.127-.095.248-.195a.05.05 0 0 1 .051-.007c2.619 1.196 5.454 1.196 8.041 0a.05.05 0 0 1 .053.007q.121.1.248.195a.05.05 0 0 1-.004.085 8 8 0 0 1-1.249.594.05.05 0 0 0-.03.03.05.05 0 0 0 .003.041c.24.465.515.909.817 1.329a.05.05 0 0 0 .056.019 13.2 13.2 0 0 0 4.001-2.02.05.05 0 0 0 .021-.037c.334-3.451-.559-6.449-2.366-9.106a.03.03 0 0 0-.02-.019m-8.198 7.307c-.789 0-1.438-.724-1.438-1.612s.637-1.613 1.438-1.613c.807 0 1.45.73 1.438 1.613 0 .888-.637 1.612-1.438 1.612m5.316 0c-.788 0-1.438-.724-1.438-1.612s.637-1.613 1.438-1.613c.807 0 1.451.73 1.438 1.613 0 .888-.631 1.612-1.438 1.612"/>
      |  </g>
      |</svg>""".stripMargin,
    Some("Discord"),
    Styles("discord")
  )

  def configure(
    helium: Helium,
    apiUrl: String,
    authors: List[String],
    currentVersion: String,
    latestVersion: Option[String],
    logo: String
  ): Helium = {
    val gitHubUrl = "https://github.com/typelevel/cats"
    val projectLinks = List(
      IconLink.external(apiUrl, apiIcon),
      IconLink.external("https://discord.gg/fjqZMuqzAp", discordIcon),
      IconLink.external(gitHubUrl, gitHubIcon)
    )

    helium.site
      .metadata(
        title = Some("Cats · Functional Abstractions for Scala"),
        description = Some(
          "The foundation for an ecosystem of pure, typeful libraries to support functional programming in Scala"
        ),
        authors = authors,
        language = Some("en"),
        version = Some(currentVersion)
      )
      .site
      .themeColors(
        primary = primary,
        secondary = secondary,
        primaryMedium = primaryMedium,
        primaryLight = primaryLight,
        text = text,
        background = background,
        bgGradient = bgGradient
      )
      .site
      .syntaxHighlightingColors(base = syntaxBase, wheel = syntaxWheel)
      .site
      .clearFontResources
      .site
      .fontSizes(
        body = px(16),
        code = em(0.85),
        title = px(32),
        header2 = px(24),
        header3 = px(20),
        header4 = px(16),
        small = px(12)
      )
      .site
      .darkMode
      .disabled
      .site
      .layout(topBarHeight = px(50))
      .site
      .topNavigationBar(
        homeLink = IconLink.internal(
          Root / "README",
          InlineSVGIcon(logo),
          text = Some("Cats"),
          options = Styles("home-link")
        ),
        navLinks = projectLinks,
        highContrast = true
      )
      .site
      .internalCSS(Root / "css")
      .site
      .favIcons(
        Favicon.external(
          "https://typelevel.org/cats/img/cats-logo.png",
          "174x199",
          "image/png"
        ),
        Favicon.internal(Root / "img" / "cats-logo.svg")
      )
      .site
      .landingPage(
        logo = Some(Image.internal(Root / "img" / "cats-logo.svg", height = Some(px(150)), alt = Some(""))),
        title = Some("Cats"),
        subtitle = Some("Functional Abstractions for Scala"),
        latestReleases = latestVersion.toList.map(ReleaseInfo("Latest Release", _)),
        license = Some("MIT"),
        titleLinks = Seq(
          ButtonLink.internal(Root / "intro.md", "Documentation"),
          LinkGroup.create(projectLinks.head, projectLinks.tail*)
        ),
        linkPanel = Some(
          LinkPanel(
            "Documentation",
            TextLink.internal(Root / "intro.md", "Introduction"),
            TextLink.internal(Root / "jump_start_guide.md", "Jump Start Guide"),
            TextLink.internal(Root / "datatypes" / "index.md", "Data Types"),
            TextLink.internal(Root / "typeclasses" / "index.md", "Type Classes")
          )
        ),
        projectLinks = Seq(
          TextLink.external(s"https://github.com/typelevel/cats/releases", "Releases")
        )
      )
      .site
      .footer()
      .site
      .pageNavigation(
        sourceBaseURL = Some("https://github.com/typelevel/cats/tree/main/docs")
      )
  }
}
