package transpiler.format.specs

// Use the XML tags emitted by the editor, including the wrappers around tabs and cards.
private[specs] object ChildGroups {
  val typography = Seq("TypographyText", "TypographyLink", "IconTypography")
  val links = Seq("TextLink", "ArrowLink", "MultiButton")
  val lists = Seq("BasicList", "BlueBasicList", "BulletedList", "NumberedList", "PublicationList")
  val accordions = Seq("NormalAccordion", "ImageAccordion")
  // SpotlightCard parses as MiniImageCard, the name used by the library.
  val sliderCards = Seq("ImageCard", "MiniImageCard", "ImageDescCard")
  val layouts = Seq(
    "FullWidthContainer", "HalfWidthContainer", "FortySixtyContainer",
    "SixtyFortyContainer", "TwentyEightyContainer", "EightyTwentyContainer"
  )

  val blocks = typography ++ links ++ lists ++ accordions ++ Seq(
    "Description", "FlexBox", "Gallery", "Slider", "TabContainer", "Table", "TitleBar"
  )

  val fullWidth = blocks ++ Seq(
    "Header", "Footer", "TitleBox", "Carousel", "Image", "FluidImage", "ImageDescCard",
    "DescriptionCardContainer", "FacultyList", "AlumniList", "StudentList", "NoticeList"
  )

  // Both columns serve several split ratios. Faculty profiles also use the second column.
  val column = links ++ Seq(
    "TitleBar", "Description", "Image", "Iframe", "FlexBox", "Slider", "BasicList",
    "BlueBasicList", "BulletedList", "NumberedCardContainer", "QuoteCard",
    "DescriptionCardContainer", "ContactCard"
  )
}
