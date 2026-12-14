import laika.ast.Image
import laika.ast.InlineSVGIcon
import laika.ast.LengthUnit.em
import laika.ast.LengthUnit.px
import laika.ast.Path.Root
import laika.ast.Styles
import laika.helium.Helium
import laika.helium.config.ButtonLink
import laika.helium.config.ColorQuintet
import laika.helium.config.Favicon
import laika.helium.config.HeliumIcon
import laika.helium.config.IconLink
import laika.helium.config.LinkPanel
import laika.helium.config.ReleaseInfo
import laika.helium.config.TextLink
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
      TextLink.external(apiUrl, "API"),
      TextLink.external("https://discord.gg/fjqZMuqzAp", "Discord"),
      IconLink.external(gitHubUrl, HeliumIcon.github)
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
          TextLink.external("https://discord.gg/6jecKqNzPB", "Discord"),
          IconLink.external(gitHubUrl, HeliumIcon.github)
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
          TextLink.external(s"https://github.com/typelevel/cats/releases", "Releases"),
          TextLink.external(apiUrl, "API")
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
