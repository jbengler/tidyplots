#' @export
print.tidycolor <- function(x, max_colors = 42, return_html = FALSE, ...) {
  print_tidycolor(x, max_colors = max_colors, return_html = return_html)
}
#' @export
c.tidycolor <- function(...) new_color_scheme(NextMethod())
#' @export
`[.tidycolor` <- function(x, i) new_color_scheme(NextMethod())
#' @export
`[[.tidycolor` <- function(x, i) new_color_scheme(NextMethod())

#' New color scheme
#'
#' For more information about the use of color schemes in tidyplots, check out this article:
#' [Color schemes](https://jbengler.github.io/tidyplots/articles/Color-schemes.html)
#'
#' @param x Character vector of hex colors. For example `x = c("#FF00FF", "#00FFFF")`.
#' @param name Name of the custom color scheme.
#' @inherit common_arguments
#'
#' @examples
#' new_color_scheme(c("#ECA669","#E06681","#8087E2","#E2D269"))
#'
#' new_color_scheme(c("#ECA669","#E06681","#8087E2","#E2D269"),
#'   name = "my_custom_color_scheme")
#'
#' @export
new_color_scheme <- function(
  x,
  name = "Untitled color scheme",
  reverse = FALSE
) {
  if (!is_hex_vector(x)) {
    cli::cli_abort("{.arg x} must be a vector of hex colors.")
  }
  if (reverse) {
    x <- rev(x)
  }
  structure(x, class = c('tidycolor', 'character'), tidycolor.name = name)
}


#' Discrete color schemes
#'
#' For more information about the use of color schemes in tidyplots, check out this article:
#' [Color schemes](https://jbengler.github.io/tidyplots/articles/Color-schemes.html)
#'
#' The signature theme of tidyplots `colors_discrete_friendly` was adapted from
#' the [Okabe & Ito](https://jfly.uni-koeln.de/color/) color palette that was designed
#' to work well for people with color vision deficiency.
#'
#' @details
#' Color schemes can be conveniently previewed by using the print method of the
#' `tidycolor` class. This will send a html preview to the RStudio Viewer pane.
#'
#' ```{r eval=FALSE}
#' colors_discrete_friendly
#' ```
#' ```{r echo=FALSE}
#' print(colors_discrete_friendly, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_discrete_seaside
#' ```
#' ```{r echo=FALSE}
#' print(colors_discrete_seaside, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_discrete_apple
#' ```
#' ```{r echo=FALSE}
#' print(colors_discrete_apple, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_discrete_friendly_long
#' ```
#' ```{r echo=FALSE}
#' print(colors_discrete_friendly_long, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_discrete_okabeito
#' ```
#' ```{r echo=FALSE}
#' print(colors_discrete_okabeito, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_discrete_ibm
#' ```
#' ```{r echo=FALSE}
#' print(colors_discrete_ibm, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_discrete_metro
#' ```
#' ```{r echo=FALSE}
#' print(colors_discrete_metro, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_discrete_candy
#' ```
#' ```{r echo=FALSE}
#' print(colors_discrete_candy, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_discrete_alger
#' ```
#' ```{r echo=FALSE}
#' print(colors_discrete_alger, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_discrete_rainbow
#' ```
#' ```{r echo=FALSE}
#' print(colors_discrete_rainbow, return_html = TRUE)
#' ```
#'
#' @md
#' @export
colors_discrete_friendly <- new_color_scheme(
  c("#0072B2", "#56B4E9", "#009E73", "#F5C710", "#E69F00", "#D55E00"),
  "colors_discrete_friendly"
)
# Bright yellow "#F0E442" replaced with darker yellow "#F5C710"
# https://easystats.github.io/see/reference/scale_color_okabeito.html
# downsample_vector(colors_discrete_friendly, 5)
#' @rdname colors_discrete_friendly
#' @export
colors_discrete_seaside <- new_color_scheme(
  c("#8ecae6", "#219ebc", "#023047", "#ffb703", "#fb8500"),
  "colors_discrete_seaside"
)
#' @rdname colors_discrete_friendly
#' @export
colors_discrete_apple <- new_color_scheme(
  c(
    "#ff3b30",
    "#ff9500",
    "#ffcc00",
    "#4cd964",
    "#5ac8fa",
    "#007aff",
    "#5856d6"
  ),
  "colors_discrete_apple"
)
#' @rdname colors_discrete_friendly
#' @export
colors_discrete_friendly_long <- new_color_scheme(
  c(
    "#CC79A7",
    "#0072B2",
    "#56B4E9",
    "#009E73",
    "#F5C710",
    "#E69F00",
    "#D55E00"
  ),
  "colors_discrete_friendly_long"
)
#' @rdname colors_discrete_friendly
#' @export
colors_discrete_okabeito <- new_color_scheme(
  unname(grDevices::palette.colors()[c(-1, -9)]),
  "colors_discrete_okabeito"
)
#' @rdname colors_discrete_friendly
#' @export
colors_discrete_ibm <- new_color_scheme(
  c("#5B8DFE", "#725DEE", "#DD227D", "#FE5F00", "#FFB109"),
  "colors_discrete_ibm"
)
#' @rdname colors_discrete_friendly
#' @export
colors_discrete_metro <- new_color_scheme(
  c("#4DACD6", "#4FAE62", "#F6C54D", "#E37D46", "#C02D45"),
  "colors_discrete_metro"
)
#' @rdname colors_discrete_friendly
#' @export
colors_discrete_candy <- new_color_scheme(
  c("#9b5de5", "#f15bb5", "#fee440", "#00bbf9", "#00f5d4"),
  "colors_discrete_candy"
)
#' @rdname colors_discrete_friendly
#' @export
colors_discrete_alger <- new_color_scheme(
  c("#000000", "#1A5B5B", "#ACC8BE", "#F4AB5C", "#D1422F"),
  "colors_discrete_alger"
)
#' @rdname colors_discrete_friendly
#' @export
colors_discrete_rainbow <- new_color_scheme(
  c(
    "#FF7777",
    "#FFAB74",
    "#FFE577",
    "#DBF47B",
    "#91E480",
    "#7CC9E5",
    "#7DA8E6",
    "#887DE6",
    "#BC7BE4"
  ),
  "colors_discrete_rainbow"
)


#' Continuous color schemes
#'
#' For more information about the use of color schemes in tidyplots, check out this article:
#' [Color schemes](https://jbengler.github.io/tidyplots/articles/Color-schemes.html)
#'
#' @details
#' Color schemes can be conveniently previewed by using the print method of the
#' `tidycolor` class. This will send a html preview to the RStudio Viewer pane.
#'
#' ```{r eval=FALSE}
#' colors_continuous_viridis
#' ```
#' ```{r echo=FALSE}
#' print(colors_continuous_viridis, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_continuous_magma
#' ```
#' ```{r echo=FALSE}
#' print(colors_continuous_magma, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_continuous_inferno
#' ```
#' ```{r echo=FALSE}
#' print(colors_continuous_inferno, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_continuous_plasma
#' ```
#' ```{r echo=FALSE}
#' print(colors_continuous_plasma, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_continuous_cividis
#' ```
#' ```{r echo=FALSE}
#' print(colors_continuous_cividis, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_continuous_rocket
#' ```
#' ```{r echo=FALSE}
#' print(colors_continuous_rocket, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_continuous_mako
#' ```
#' ```{r echo=FALSE}
#' print(colors_continuous_mako, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_continuous_turbo
#' ```
#' ```{r echo=FALSE}
#' print(colors_continuous_turbo, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_continuous_bluepinkyellow
#' ```
#' ```{r echo=FALSE}
#' print(colors_continuous_bluepinkyellow, return_html = TRUE)
#' ```
#'
#' @md
#' @export
colors_continuous_viridis <- new_color_scheme(
  # Colors of viridisLite::viridis(265)
  # fmt: skip
  c(
    "#440154FF", "#440256FF", "#450457FF", "#450559FF", "#46075AFF", "#46085CFF",
    "#460A5DFF", "#460B5EFF", "#470D60FF", "#470E61FF", "#470F62FF", "#471164FF",
    "#471264FF", "#481466FF", "#481568FF", "#481768FF", "#481769FF", "#48196BFF",
    "#481A6CFF", "#481B6DFF", "#481C6EFF", "#481E6FFF", "#481F70FF", "#482071FF",
    "#482173FF", "#482374FF", "#482475FF", "#482576FF", "#482677FF", "#482878FF",
    "#482979FF", "#472A7AFF", "#472C7AFF", "#472D7BFF", "#472E7CFF", "#472F7DFF",
    "#46307EFF", "#46327EFF", "#46337FFF", "#463480FF", "#453581FF", "#453681FF",
    "#453881FF", "#443983FF", "#443A83FF", "#443A83FF", "#443C84FF", "#433E84FF",
    "#433E85FF", "#423F85FF", "#424086FF", "#424186FF", "#414287FF", "#414487FF",
    "#404588FF", "#404688FF", "#3F4788FF", "#3F4889FF", "#3E4989FF", "#3E4A89FF",
    "#3E4C8AFF", "#3D4D8AFF", "#3D4E8AFF", "#3C4F8AFF", "#3C508BFF", "#3B518BFF",
    "#3B528BFF", "#3A538BFF", "#3A548CFF", "#39558CFF", "#39568CFF", "#38578CFF",
    "#38598CFF", "#37598CFF", "#375A8CFF", "#375B8DFF", "#365C8DFF", "#365D8DFF",
    "#355E8DFF", "#355F8DFF", "#34608DFF", "#34618DFF", "#33628DFF", "#33638DFF",
    "#32648EFF", "#32658EFF", "#31668EFF", "#31678EFF", "#31688EFF", "#30698EFF",
    "#306A8EFF", "#2F6B8EFF", "#2F6C8EFF", "#2E6D8EFF", "#2E6E8EFF", "#2E6F8EFF",
    "#2D708EFF", "#2D718EFF", "#2C718EFF", "#2C728EFF", "#2C738EFF", "#2B748EFF",
    "#2B758EFF", "#2B758EFF", "#2A768EFF", "#2A778EFF", "#2A788EFF", "#29798EFF",
    "#297A8EFF", "#297B8EFF", "#287C8EFF", "#287D8EFF", "#277E8EFF", "#277F8EFF",
    "#27808EFF", "#26818EFF", "#26828EFF", "#26828EFF", "#25838EFF", "#25848EFF",
    "#25858EFF", "#24868EFF", "#24878EFF", "#23888EFF", "#23898EFF", "#238A8DFF",
    "#228B8DFF", "#228C8DFF", "#228D8DFF", "#218E8DFF", "#218F8DFF", "#21908DFF",
    "#21908CFF", "#21928CFF", "#20928CFF", "#20928CFF", "#20938CFF", "#1F948CFF",
    "#1F958BFF", "#1F968BFF", "#1F978BFF", "#1F988BFF", "#1F998AFF", "#1F9A8AFF",
    "#1E9B8AFF", "#1E9C89FF", "#1E9D89FF", "#1F9E89FF", "#1F9F88FF", "#1FA088FF",
    "#1FA188FF", "#1FA187FF", "#1FA287FF", "#20A386FF", "#20A486FF", "#21A585FF",
    "#21A685FF", "#22A785FF", "#22A884FF", "#22A983FF", "#24AA83FF", "#25AB82FF",
    "#25AB82FF", "#25AD82FF", "#26AD81FF", "#27AD81FF", "#28AE80FF", "#29AF7FFF",
    "#2BB07FFF", "#2CB17EFF", "#2DB27DFF", "#2EB37CFF", "#2FB47CFF", "#31B57BFF",
    "#32B67AFF", "#34B679FF", "#35B779FF", "#37B878FF", "#38B977FF", "#3ABA76FF",
    "#3BBB75FF", "#3DBC74FF", "#3FBC73FF", "#40BD72FF", "#41BE71FF", "#43BF70FF",
    "#45C06FFF", "#47C16EFF", "#49C16DFF", "#4BC16CFF", "#4DC36BFF", "#4FC36BFF",
    "#51C56AFF", "#53C569FF", "#55C568FF", "#57C666FF", "#59C765FF", "#5BC864FF",
    "#5DC863FF", "#5EC962FF", "#61CA60FF", "#63CB5FFF", "#65CB5EFF", "#67CC5CFF",
    "#69CD5BFF", "#6CCD5AFF", "#6ECE58FF", "#70CF57FF", "#73D056FF", "#75D054FF",
    "#77D153FF", "#79D151FF", "#7BD250FF", "#7ED34EFF", "#80D34DFF", "#83D44CFF",
    "#85D54AFF", "#88D548FF", "#8AD647FF", "#8DD645FF", "#8FD744FF", "#91D742FF",
    "#94D741FF", "#96D83FFF", "#99D83DFF", "#9CD93CFF", "#9ED93BFF", "#A1DA38FF",
    "#A3DA37FF", "#A6DB36FF", "#A8DB34FF", "#AADC32FF", "#ADDC30FF", "#B0DD2FFF",
    "#B2DD2DFF", "#B5DE2BFF", "#B8DE29FF", "#BADE28FF", "#BDDF26FF", "#C0DF25FF",
    "#C2DF23FF", "#C4E021FF", "#C7E020FF", "#C9E11FFF", "#CCE11EFF", "#CFE11CFF",
    "#D1E21BFF", "#D4E21AFF", "#D7E219FF", "#D9E319FF", "#DBE319FF", "#DEE318FF",
    "#E0E318FF", "#E3E418FF", "#E6E419FF", "#E8E419FF", "#EBE51AFF", "#EDE51BFF",
    "#EFE51CFF", "#F1E51DFF", "#F4E61EFF", "#F6E620FF", "#F8E621FF", "#FBE723FF",
    "#FDE725FF"
  ),
  name = "colors_continuous_viridis"
)
#' @rdname colors_continuous_viridis
#' @export
colors_continuous_magma <- new_color_scheme(
  # Colors of viridisLite::magma(265)
  # fmt: skip
  c(
    "#000004FF", "#010005FF", "#010106FF", "#010108FF", "#020109FF", "#02020BFF",
    "#02020DFF", "#03030EFF", "#030311FF", "#040413FF", "#050415FF", "#060517FF",
    "#060519FF", "#06051BFF", "#08071DFF", "#08071FFF", "#090721FF", "#0A0923FF",
    "#0B0925FF", "#0C0927FF", "#0D0A2AFF", "#0F0B2CFF", "#100B2EFF", "#110C2FFF",
    "#120D32FF", "#130D34FF", "#140E36FF", "#150E38FF", "#160F3BFF", "#180F3DFF",
    "#19103FFF", "#1A1042FF", "#1C1044FF", "#1D1147FF", "#1E1149FF", "#20114BFF",
    "#21114DFF", "#22114FFF", "#231252FF", "#251254FF", "#261257FF", "#281159FF",
    "#2A115BFF", "#2B115EFF", "#2D1160FF", "#2E1162FF", "#301164FF", "#321166FF",
    "#331068FF", "#35106AFF", "#37106BFF", "#38106CFF", "#390F6FFF", "#3B0F70FF",
    "#3D0F71FF", "#3F0F72FF", "#400F74FF", "#420F75FF", "#440F76FF", "#451077FF",
    "#471078FF", "#491078FF", "#4A1079FF", "#4C117AFF", "#4E117BFF", "#4F127BFF",
    "#51127CFF", "#52137CFF", "#53137DFF", "#55147DFF", "#57157EFF", "#58157EFF",
    "#5A167EFF", "#5B167FFF", "#5C167FFF", "#5E187FFF", "#5F187FFF", "#611880FF",
    "#631980FF", "#641A80FF", "#661A80FF", "#671B80FF", "#681C81FF", "#6A1C81FF",
    "#6B1D81FF", "#6D1D81FF", "#6E1E81FF", "#701F81FF", "#721F81FF", "#732081FF",
    "#752181FF", "#762181FF", "#782281FF", "#792282FF", "#7B2382FF", "#7C2382FF",
    "#7D2482FF", "#802582FF", "#812581FF", "#822681FF", "#842681FF", "#852781FF",
    "#872781FF", "#882781FF", "#8A2981FF", "#8B2981FF", "#8D2981FF", "#8F2A81FF",
    "#902A81FF", "#922B81FF", "#932B80FF", "#942C80FF", "#962C80FF", "#982D80FF",
    "#992D80FF", "#9B2E7FFF", "#9C2E7FFF", "#9E2F7FFF", "#A02F7FFF", "#A1307EFF",
    "#A3307EFF", "#A5317EFF", "#A6317DFF", "#A8327DFF", "#AA337DFF", "#AB337CFF",
    "#AC347CFF", "#AE347BFF", "#AF357BFF", "#B1357BFF", "#B3367AFF", "#B4367AFF",
    "#B63679FF", "#B73779FF", "#B93779FF", "#BB3978FF", "#BC3978FF", "#BE3977FF",
    "#BF3A77FF", "#C03A76FF", "#C33B75FF", "#C43C75FF", "#C53C74FF", "#C73D73FF",
    "#C83E73FF", "#CA3E72FF", "#CC3F71FF", "#CD4071FF", "#CF4070FF", "#D0416FFF",
    "#D2426FFF", "#D3436EFF", "#D5446DFF", "#D6456CFF", "#D8456CFF", "#D9466BFF",
    "#DA476AFF", "#DC4869FF", "#DD4968FF", "#DF4968FF", "#DF4B68FF", "#E14D66FF",
    "#E34D66FF", "#E34E64FF", "#E44F64FF", "#E65164FF", "#E75263FF", "#E85362FF",
    "#E95562FF", "#EA5661FF", "#EB5760FF", "#EC5860FF", "#ED5A5FFF", "#EE5B5EFF",
    "#EF5D5EFF", "#F05F5EFF", "#F1605DFF", "#F2625DFF", "#F2645CFF", "#F3655CFF",
    "#F4675CFF", "#F4695CFF", "#F56B5CFF", "#F66C5CFF", "#F66D5CFF", "#F76F5CFF",
    "#F7715CFF", "#F8735CFF", "#F8755CFF", "#F9775DFF", "#F9795DFF", "#F97A5DFF",
    "#F97C5DFF", "#FA7E5EFF", "#FA805EFF", "#FA825FFF", "#FB845FFF", "#FB8660FF",
    "#FB8861FF", "#FC8961FF", "#FC8A62FF", "#FC8C63FF", "#FC8E64FF", "#FC9065FF",
    "#FD9266FF", "#FD9467FF", "#FD9668FF", "#FD9869FF", "#FD9A6AFF", "#FD9B6BFF",
    "#FE9D6CFF", "#FE9F6DFF", "#FEA16EFF", "#FEA26FFF", "#FEA470FF", "#FEA672FF",
    "#FEA873FF", "#FEAA74FF", "#FEAB75FF", "#FEAD77FF", "#FEAF77FF", "#FEB179FF",
    "#FEB37BFF", "#FEB57BFF", "#FEB67DFF", "#FEB87EFF", "#FEBA80FF", "#FEBC81FF",
    "#FEBD82FF", "#FEBF84FF", "#FEC185FF", "#FEC287FF", "#FEC488FF", "#FEC68AFF",
    "#FEC88CFF", "#FECA8DFF", "#FECC8FFF", "#FECD90FF", "#FECF92FF", "#FED194FF",
    "#FED395FF", "#FED596FF", "#FED799FF", "#FED89AFF", "#FDD99BFF", "#FDDB9DFF",
    "#FDDD9FFF", "#FDDFA1FF", "#FDE1A2FF", "#FDE3A4FF", "#FDE4A6FF", "#FDE6A8FF",
    "#FDE8A9FF", "#FDEAABFF", "#FDEBADFF", "#FCEDAFFF", "#FCEFB1FF", "#FCF0B2FF",
    "#FCF2B4FF", "#FCF4B6FF", "#FCF6B8FF", "#FCF7B9FF", "#FCF9BBFF", "#FCFBBDFF",
    "#FCFDBFFF"
  ),
  "colors_continuous_magma"
)
#' @rdname colors_continuous_viridis
#' @export
colors_continuous_inferno <- new_color_scheme(
  # Colors of viridisLite::inferno(265)
  # fmt: skip
  c(
    "#000004FF", "#010005FF", "#010106FF", "#010108FF", "#02010AFF", "#02020CFF",
    "#02020EFF", "#030210FF", "#040311FF", "#040313FF", "#050416FF", "#060418FF",
    "#07051AFF", "#08051CFF", "#09051EFF", "#0A0720FF", "#0A0723FF", "#0B0725FF",
    "#0C0827FF", "#0D082AFF", "#0F092CFF", "#10092EFF", "#110A31FF", "#120A32FF",
    "#140B35FF", "#150B37FF", "#160B39FF", "#180C3CFF", "#190C3EFF", "#1B0C41FF",
    "#1C0C43FF", "#1E0C45FF", "#1F0C48FF", "#210C4AFF", "#230C4CFF", "#240C4EFF",
    "#250C51FF", "#280B52FF", "#290B54FF", "#2A0B56FF", "#2C0B58FF", "#2E0A5AFF",
    "#300A5CFF", "#320A5DFF", "#330A5FFF", "#350A60FF", "#370962FF", "#380962FF",
    "#3A0963FF", "#3C0964FF", "#3D0965FF", "#3E0966FF", "#400A67FF", "#420A68FF",
    "#440A68FF", "#450A69FF", "#470B6AFF", "#490B6AFF", "#4A0C6BFF", "#4C0C6BFF",
    "#4D0D6CFF", "#4F0D6CFF", "#510E6CFF", "#520E6DFF", "#540F6DFF", "#550F6DFF",
    "#56106EFF", "#59106EFF", "#5A116EFF", "#5B126EFF", "#5D126EFF", "#5E136EFF",
    "#60136EFF", "#61136EFF", "#63156EFF", "#64156EFF", "#66156EFF", "#68166EFF",
    "#69166EFF", "#6B176EFF", "#6C186EFF", "#6D186EFF", "#6F196EFF", "#71196EFF",
    "#721A6EFF", "#741A6EFF", "#751B6EFF", "#771C6DFF", "#781C6DFF", "#7A1D6DFF",
    "#7C1D6DFF", "#7D1E6DFF", "#7F1E6CFF", "#801F6CFF", "#82206CFF", "#84206BFF",
    "#85216BFF", "#86216BFF", "#88226AFF", "#89226AFF", "#8B2369FF", "#8D2369FF",
    "#8E2369FF", "#8F2568FF", "#912568FF", "#922568FF", "#942667FF", "#962667FF",
    "#972766FF", "#992766FF", "#9A2865FF", "#9B2964FF", "#9D2964FF", "#9F2A63FF",
    "#A02A63FF", "#A22B62FF", "#A32C61FF", "#A52C60FF", "#A62D60FF", "#A82E5FFF",
    "#A92E5EFF", "#AB2F5EFF", "#AD305DFF", "#AE305CFF", "#B0315BFF", "#B1325AFF",
    "#B2325AFF", "#B43359FF", "#B53458FF", "#B73557FF", "#B83556FF", "#BA3555FF",
    "#BB3754FF", "#BC3754FF", "#BE3853FF", "#C03952FF", "#C03A51FF", "#C23A50FF",
    "#C33B4FFF", "#C43C4EFF", "#C63D4DFF", "#C73E4CFF", "#C83F4BFF", "#CA404AFF",
    "#CB4149FF", "#CC4248FF", "#CE4347FF", "#CF4446FF", "#D04545FF", "#D24644FF",
    "#D34743FF", "#D44842FF", "#D54A41FF", "#D74B3FFF", "#D84C3EFF", "#D94D3DFF",
    "#DA4E3CFF", "#DB4F3BFF", "#DC513AFF", "#DE5239FF", "#DF5237FF", "#E05437FF",
    "#E05636FF", "#E15635FF", "#E25834FF", "#E35932FF", "#E45B31FF", "#E55C30FF",
    "#E65D2FFF", "#E75E2EFF", "#E8602DFF", "#E9612BFF", "#EA632AFF", "#EB6429FF",
    "#EB6628FF", "#EC6726FF", "#ED6925FF", "#EE6A24FF", "#EF6C23FF", "#EF6E21FF",
    "#F06F20FF", "#F1711FFF", "#F1731DFF", "#F2741CFF", "#F3751BFF", "#F3781AFF",
    "#F47918FF", "#F57A18FF", "#F57C16FF", "#F67E14FF", "#F67F13FF", "#F68113FF",
    "#F78311FF", "#F7840FFF", "#F8860FFF", "#F8880DFF", "#F88A0CFF", "#F98B0BFF",
    "#F98C0AFF", "#F98E09FF", "#FA9008FF", "#FA9207FF", "#FA9407FF", "#FB9606FF",
    "#FB9706FF", "#FB9906FF", "#FB9B06FF", "#FB9D07FF", "#FC9F07FF", "#FCA108FF",
    "#FCA309FF", "#FCA50AFF", "#FCA60CFF", "#FCA70DFF", "#FCA90EFF", "#FCAB10FF",
    "#FCAD12FF", "#FCAF13FF", "#FCB115FF", "#FCB317FF", "#FCB519FF", "#FBB71BFF",
    "#FBB91EFF", "#FBBB20FF", "#FBBD22FF", "#FBBF24FF", "#FAC127FF", "#FAC328FF",
    "#FAC52BFF", "#FAC62DFF", "#F9C72FFF", "#F9C932FF", "#F9CB35FF", "#F8CD37FF",
    "#F8CF3AFF", "#F7D13DFF", "#F7D340FF", "#F6D543FF", "#F6D746FF", "#F5D949FF",
    "#F5DB4BFF", "#F4DD4EFF", "#F4DE52FF", "#F4E055FF", "#F3E259FF", "#F3E45CFF",
    "#F2E65FFF", "#F2E763FF", "#F2E967FF", "#F1EB6BFF", "#F1EC6FFF", "#F1EE73FF",
    "#F1F077FF", "#F1F17AFF", "#F2F37FFF", "#F2F483FF", "#F3F587FF", "#F3F68BFF",
    "#F4F88FFF", "#F5F993FF", "#F6FA97FF", "#F8FB9AFF", "#F9FC9DFF", "#FAFDA1FF",
    "#FCFFA4FF"
  ),
  "colors_continuous_inferno"
)
#' @rdname colors_continuous_viridis
#' @export
colors_continuous_plasma <- new_color_scheme(
  # Colors of viridisLite::plasma(265)
  # fmt: skip
  c(
    "#0D0887FF", "#100788FF", "#130789FF", "#16078AFF", "#19068CFF", "#1B068DFF",
    "#1C068EFF", "#1F068FFF", "#220690FF", "#230691FF", "#250591FF", "#270592FF",
    "#290593FF", "#2B0594FF", "#2D0595FF", "#2E0595FF", "#300597FF", "#320597FF",
    "#340597FF", "#360498FF", "#370499FF", "#38049AFF", "#3B049AFF", "#3C049BFF",
    "#3E049CFF", "#3F049CFF", "#41049DFF", "#43039EFF", "#44039EFF", "#46039FFF",
    "#48039FFF", "#4903A0FF", "#4B03A1FF", "#4C02A1FF", "#4E02A2FF", "#5002A2FF",
    "#5102A3FF", "#5202A3FF", "#5502A4FF", "#5601A4FF", "#5701A4FF", "#5901A5FF",
    "#5A01A5FF", "#5C01A6FF", "#5D01A6FF", "#5F01A6FF", "#6001A6FF", "#6200A7FF",
    "#6300A7FF", "#6500A7FF", "#6600A7FF", "#6700A8FF", "#6900A8FF", "#6A00A8FF",
    "#6C00A8FF", "#6E00A8FF", "#6F00A8FF", "#7100A8FF", "#7201A8FF", "#7401A8FF",
    "#7501A8FF", "#7701A8FF", "#7801A8FF", "#7A02A8FF", "#7B02A8FF", "#7D03A8FF",
    "#7E03A8FF", "#7F04A8FF", "#8104A7FF", "#8205A7FF", "#8405A7FF", "#8505A6FF",
    "#8707A6FF", "#8708A6FF", "#8908A6FF", "#8A09A5FF", "#8C0AA5FF", "#8E0BA5FF",
    "#8E0CA4FF", "#900DA4FF", "#910EA3FF", "#920FA3FF", "#9410A2FF", "#9511A1FF",
    "#9613A1FF", "#9814A0FF", "#99159FFF", "#9A169FFF", "#9C179EFF", "#9D189DFF",
    "#9E199DFF", "#A01A9CFF", "#A11B9BFF", "#A21D9AFF", "#A31E9AFF", "#A51F99FF",
    "#A62098FF", "#A72197FF", "#A82296FF", "#A92395FF", "#AB2394FF", "#AC2594FF",
    "#AD2794FF", "#AD2792FF", "#AF2892FF", "#B12991FF", "#B12A90FF", "#B22B8FFF",
    "#B32D8EFF", "#B42E8DFF", "#B52F8CFF", "#B6308BFF", "#B7318AFF", "#B83289FF",
    "#BA3388FF", "#BB3488FF", "#BC3587FF", "#BD3786FF", "#BE3885FF", "#BF3984FF",
    "#C03A83FF", "#C13B82FF", "#C23C81FF", "#C33D80FF", "#C43E7FFF", "#C5407EFF",
    "#C6417DFF", "#C7427CFF", "#C8437BFF", "#C9447AFF", "#CA457AFF", "#CB467AFF",
    "#CC4678FF", "#CC4878FF", "#CC4A77FF", "#CD4A76FF", "#CE4B75FF", "#CF4C74FF",
    "#D04D73FF", "#D14E72FF", "#D24F71FF", "#D35171FF", "#D45270FF", "#D5536FFF",
    "#D5546EFF", "#D6556DFF", "#D7566CFF", "#D8576BFF", "#D9586AFF", "#DA5A6AFF",
    "#DA5B69FF", "#DB5C68FF", "#DC5D67FF", "#DD5E66FF", "#DE5F65FF", "#DE6064FF",
    "#DF6263FF", "#E06363FF", "#E16462FF", "#E26561FF", "#E26560FF", "#E2675FFF",
    "#E3695FFF", "#E5695DFF", "#E56A5DFF", "#E56B5DFF", "#E66D5CFF", "#E76E5BFF",
    "#E76F5AFF", "#E87059FF", "#E97158FF", "#E97257FF", "#EA7457FF", "#EB7556FF",
    "#EB7655FF", "#EC7754FF", "#ED7953FF", "#ED7A52FF", "#EE7B51FF", "#EF7C51FF",
    "#EF7E50FF", "#F07F4FFF", "#F0804EFF", "#F1814DFF", "#F1824CFF", "#F2844BFF",
    "#F3854BFF", "#F3864AFF", "#F48849FF", "#F48848FF", "#F58A47FF", "#F58C47FF",
    "#F58C46FF", "#F68E44FF", "#F69044FF", "#F79044FF", "#F79243FF", "#F79342FF",
    "#F89441FF", "#F89540FF", "#F9973FFF", "#F9983EFF", "#F99A3EFF", "#FA9B3DFF",
    "#FA9C3CFF", "#FA9E3BFF", "#FB9F3AFF", "#FBA139FF", "#FBA238FF", "#FCA338FF",
    "#FCA537FF", "#FCA636FF", "#FCA835FF", "#FCA934FF", "#FDAA33FF", "#FDAC33FF",
    "#FDAD32FF", "#FDAF31FF", "#FDB030FF", "#FDB22FFF", "#FDB32FFF", "#FDB42FFF",
    "#FDB62EFF", "#FEB72DFF", "#FEB92CFF", "#FEBA2CFF", "#FEBC2BFF", "#FEBD2AFF",
    "#FEBE2AFF", "#FEC029FF", "#FDC229FF", "#FDC328FF", "#FDC527FF", "#FDC627FF",
    "#FDC827FF", "#FDCA26FF", "#FDCB26FF", "#FCCD25FF", "#FCCE25FF", "#FCD025FF",
    "#FCD225FF", "#FBD324FF", "#FBD424FF", "#FBD724FF", "#FAD824FF", "#FAD924FF",
    "#F9DB24FF", "#F9DD25FF", "#F8DE25FF", "#F8E025FF", "#F8E125FF", "#F7E325FF",
    "#F7E525FF", "#F6E726FF", "#F6E826FF", "#F5E926FF", "#F5EC27FF", "#F4ED27FF",
    "#F3EE27FF", "#F3F027FF", "#F2F227FF", "#F1F426FF", "#F1F525FF", "#F0F724FF",
    "#F0F921FF"
  ),
  "colors_continuous_plasma"
)
#' @rdname colors_continuous_viridis
#' @export
colors_continuous_cividis <- new_color_scheme(
  # Colors of viridisLite::cividis(265)
  # fmt: skip
  c(
    "#00204DFF", "#00214EFF", "#002250FF", "#002252FF", "#002353FF", "#002455FF",
    "#002557FF", "#002558FF", "#002659FF", "#00275BFF", "#00275DFF", "#00285FFF",
    "#002961FF", "#002A62FF", "#002A64FF", "#002A66FF", "#002C68FF", "#002C69FF",
    "#002C6BFF", "#002D6DFF", "#002E6EFF", "#002E6FFF", "#002F6FFF", "#002F6FFF",
    "#00306FFF", "#00306FFF", "#00316FFF", "#00326FFF", "#00336FFF", "#00336FFF",
    "#00346FFF", "#00356EFF", "#01366EFF", "#05366EFF", "#0A376EFF", "#0E386EFF",
    "#11386DFF", "#14396DFF", "#173A6DFF", "#193B6DFF", "#1C3B6DFF", "#1E3C6DFF",
    "#203D6DFF", "#223E6CFF", "#233E6CFF", "#253E6CFF", "#27406CFF", "#29406CFF",
    "#2A406CFF", "#2C416CFF", "#2D426CFF", "#2E436CFF", "#30436CFF", "#31446BFF",
    "#32456BFF", "#34456BFF", "#35466BFF", "#36476BFF", "#38486BFF", "#39486BFF",
    "#3A496BFF", "#3B4A6BFF", "#3D4A6BFF", "#3E4B6BFF", "#3F4C6BFF", "#404D6BFF",
    "#414D6BFF", "#424E6BFF", "#434F6BFF", "#444F6BFF", "#45506BFF", "#47516BFF",
    "#48526BFF", "#49526BFF", "#49526BFF", "#4A546BFF", "#4B546CFF", "#4C546CFF",
    "#4D556CFF", "#4E566CFF", "#4F576CFF", "#50576CFF", "#51586CFF", "#52596CFF",
    "#53596CFF", "#545A6CFF", "#555B6DFF", "#565C6DFF", "#575C6DFF", "#585D6DFF",
    "#595E6DFF", "#595F6DFF", "#5A5F6DFF", "#5B606EFF", "#5C616EFF", "#5D616EFF",
    "#5E626EFF", "#5F636EFF", "#60646FFF", "#61646FFF", "#62646FFF", "#63666FFF",
    "#64666FFF", "#64666FFF", "#646770FF", "#656970FF", "#666970FF", "#676970FF",
    "#686A71FF", "#696B71FF", "#6A6C71FF", "#6B6C71FF", "#6C6D72FF", "#6C6E72FF",
    "#6D6E72FF", "#6E6F73FF", "#6F7073FF", "#707173FF", "#717174FF", "#727274FF",
    "#727374FF", "#737475FF", "#747475FF", "#757575FF", "#767676FF", "#777776FF",
    "#787777FF", "#787877FF", "#797977FF", "#7A7A78FF", "#7B7A78FF", "#7C7A78FF",
    "#7C7B78FF", "#7D7D78FF", "#7E7D78FF", "#7F7D78FF", "#807E79FF", "#817F79FF",
    "#828079FF", "#838079FF", "#848179FF", "#848279FF", "#858379FF", "#868379FF",
    "#878479FF", "#888579FF", "#898679FF", "#8A8779FF", "#8B8779FF", "#8C8879FF",
    "#8D8979FF", "#8E8A79FF", "#8F8A79FF", "#908B79FF", "#918C78FF", "#928D78FF",
    "#938E78FF", "#948E78FF", "#958F78FF", "#969078FF", "#979178FF", "#989278FF",
    "#989278FF", "#999278FF", "#9A9377FF", "#9B9477FF", "#9C9577FF", "#9D9677FF",
    "#9E9677FF", "#9F9777FF", "#A09877FF", "#A19976FF", "#A29A76FF", "#A39A76FF",
    "#A49B76FF", "#A59C76FF", "#A69D75FF", "#A89E75FF", "#A99F75FF", "#AA9F75FF",
    "#ABA074FF", "#ACA174FF", "#ADA274FF", "#AEA374FF", "#AFA473FF", "#B0A473FF",
    "#B1A573FF", "#B2A672FF", "#B3A772FF", "#B4A872FF", "#B5A971FF", "#B5A971FF",
    "#B6A971FF", "#B7AA71FF", "#B8AB70FF", "#B9AC70FF", "#BAAD70FF", "#BBAE6FFF",
    "#BCAF6FFF", "#BEAF6FFF", "#BFB06EFF", "#C0B16EFF", "#C1B26DFF", "#C2B36DFF",
    "#C3B46DFF", "#C4B56CFF", "#C5B56CFF", "#C6B66BFF", "#C7B76BFF", "#C8B86AFF",
    "#C9B96AFF", "#CBBA69FF", "#CCBB69FF", "#CDBC68FF", "#CEBC68FF", "#CFBD67FF",
    "#D0BE67FF", "#D1BF66FF", "#D2C066FF", "#D3C166FF", "#D3C164FF", "#D5C264FF",
    "#D7C364FF", "#D7C463FF", "#D8C563FF", "#D9C562FF", "#DAC661FF", "#DBC761FF",
    "#DCC860FF", "#DDC95FFF", "#DECA5FFF", "#E0CB5EFF", "#E1CC5DFF", "#E2CD5CFF",
    "#E3CE5CFF", "#E4CF5BFF", "#E5D05AFF", "#E6D159FF", "#E8D259FF", "#E9D358FF",
    "#EAD357FF", "#EBD456FF", "#ECD555FF", "#EDD654FF", "#EED753FF", "#F0D852FF",
    "#F1D951FF", "#F2DA50FF", "#F3DB4FFF", "#F3DC4EFF", "#F5DC4EFF", "#F7DD4DFF",
    "#F7DE4CFF", "#F8DF4BFF", "#F9E04AFF", "#FAE149FF", "#FCE247FF", "#FDE346FF",
    "#FEE445FF", "#FFE544FF", "#FFE642FF", "#FFE742FF", "#FFE843FF", "#FFE944FF",
    "#FFEA46FF"
  ),
  "colors_continuous_cividis"
)
#' @rdname colors_continuous_viridis
#' @export
colors_continuous_rocket <- new_color_scheme(
  # Colors of viridisLite::rocket(265)
  # fmt: skip
  c(
    "#03051AFF", "#04051AFF", "#05061BFF", "#06071CFF", "#07071DFF", "#08081EFF",
    "#0A091FFF", "#0B0920FF", "#0D0A21FF", "#0E0B22FF", "#0F0B23FF", "#110C24FF",
    "#120D25FF", "#140E26FF", "#150E27FF", "#170E27FF", "#170F28FF", "#190F29FF",
    "#1A112AFF", "#1C112BFF", "#1D112CFF", "#1F122DFF", "#20122EFF", "#211330FF",
    "#221331FF", "#241432FF", "#251433FF", "#271534FF", "#281535FF", "#2A1636FF",
    "#2B1637FF", "#2D1738FF", "#2E1739FF", "#30173AFF", "#31183BFF", "#33183CFF",
    "#34193DFF", "#35193EFF", "#36193FFF", "#381A40FF", "#391A41FF", "#3B1A42FF",
    "#3D1A42FF", "#3E1B42FF", "#3F1B44FF", "#411B44FF", "#421B45FF", "#441C46FF",
    "#451C47FF", "#471C48FF", "#481C48FF", "#491D49FF", "#4B1D4AFF", "#4C1D4BFF",
    "#4E1D4BFF", "#501D4CFF", "#511E4DFF", "#531E4DFF", "#541E4EFF", "#561E4FFF",
    "#581E4FFF", "#591E50FF", "#5B1E51FF", "#5C1E51FF", "#5E1F52FF", "#601F52FF",
    "#611F53FF", "#621F53FF", "#641F54FF", "#651F54FF", "#671F55FF", "#691F55FF",
    "#6A1F56FF", "#6C1F56FF", "#6D1F56FF", "#6F1F57FF", "#701F57FF", "#721F57FF",
    "#741F58FF", "#751F58FF", "#761F58FF", "#791F59FF", "#7A1F59FF", "#7B1F59FF",
    "#7D1F5AFF", "#7F1E5AFF", "#811E5AFF", "#821E5AFF", "#841E5AFF", "#861E5BFF",
    "#871E5BFF", "#891E5BFF", "#8B1D5BFF", "#8C1D5BFF", "#8E1D5BFF", "#901D5BFF",
    "#921C5BFF", "#931C5BFF", "#941C5BFF", "#961C5BFF", "#981B5BFF", "#991B5BFF",
    "#9B1B5BFF", "#9D1B5BFF", "#9E1A5BFF", "#A01A5BFF", "#A21A5BFF", "#A3195BFF",
    "#A5195BFF", "#A7195AFF", "#A9185AFF", "#AA185AFF", "#AB185AFF", "#AD1759FF",
    "#AF1759FF", "#B01759FF", "#B21758FF", "#B41658FF", "#B51657FF", "#B71657FF",
    "#B91657FF", "#BA1656FF", "#BC1656FF", "#BD1655FF", "#BE1654FF", "#C11754FF",
    "#C21753FF", "#C31753FF", "#C51852FF", "#C61951FF", "#C81951FF", "#C91951FF",
    "#CB1B4FFF", "#CC1B4EFF", "#CE1C4EFF", "#CE1D4EFF", "#D01E4DFF", "#D11F4CFF",
    "#D2204CFF", "#D3214BFF", "#D5224AFF", "#D62449FF", "#D72549FF", "#D82748FF",
    "#D92847FF", "#DB2946FF", "#DC2B46FF", "#DD2C45FF", "#DE2E44FF", "#DF2F44FF",
    "#E03143FF", "#E13342FF", "#E23442FF", "#E33541FF", "#E43841FF", "#E53940FF",
    "#E63A40FF", "#E73C3FFF", "#E83E3FFF", "#E8403EFF", "#E8413EFF", "#EA433EFF",
    "#EB453EFF", "#EB473EFF", "#EB493EFF", "#EC4B3EFF", "#EC4D3EFF", "#ED4F3EFF",
    "#ED513EFF", "#EE523FFF", "#EE543FFF", "#EF5640FF", "#EF5840FF", "#EF5A41FF",
    "#F05C42FF", "#F05E42FF", "#F06043FF", "#F16244FF", "#F16445FF", "#F16646FF",
    "#F26747FF", "#F26948FF", "#F26B49FF", "#F26D4BFF", "#F26E4CFF", "#F3704DFF",
    "#F3724EFF", "#F3744FFF", "#F37551FF", "#F37751FF", "#F47953FF", "#F47B54FF",
    "#F47C56FF", "#F47E57FF", "#F48059FF", "#F4825AFF", "#F4835CFF", "#F4845DFF",
    "#F4875EFF", "#F58860FF", "#F58A61FF", "#F58B63FF", "#F58D64FF", "#F58F66FF",
    "#F59067FF", "#F59269FF", "#F5946BFF", "#F5966CFF", "#F5976EFF", "#F59970FF",
    "#F69B71FF", "#F69C73FF", "#F69D75FF", "#F6A077FF", "#F6A178FF", "#F6A279FF",
    "#F6A47BFF", "#F6A57DFF", "#F6A77FFF", "#F6A981FF", "#F6AA82FF", "#F6AC84FF",
    "#F6AD86FF", "#F6AF88FF", "#F6B08AFF", "#F6B28CFF", "#F6B38EFF", "#F6B490FF",
    "#F6B791FF", "#F6B893FF", "#F6B995FF", "#F6BB97FF", "#F6BC99FF", "#F6BE9BFF",
    "#F6BF9DFF", "#F6C19FFF", "#F7C2A2FF", "#F7C4A4FF", "#F7C6A6FF", "#F7C7A8FF",
    "#F7C9AAFF", "#F7CAABFF", "#F7CCAEFF", "#F7CDB0FF", "#F7CEB2FF", "#F7D0B4FF",
    "#F8D0B7FF", "#F8D2B9FF", "#F8D4BBFF", "#F8D5BDFF", "#F8D6BFFF", "#F8D8C1FF",
    "#F8D9C4FF", "#F8DBC6FF", "#F8DCC8FF", "#F9DECAFF", "#F9DFCBFF", "#F9E0CEFF",
    "#F9E2D0FF", "#F9E3D2FF", "#F9E5D4FF", "#FAE6D6FF", "#FAE8D8FF", "#FAE9DAFF",
    "#FAEBDDFF"
  ),
  "colors_continuous_rocket"
)
#' @rdname colors_continuous_viridis
#' @export
colors_continuous_mako <- new_color_scheme(
  # Colors of viridisLite::mako(265)
  # fmt: skip
  c(
    "#0B0405FF", "#0D0406FF", "#0E0508FF", "#0F0609FF", "#10060AFF", "#11070CFF",
    "#12080DFF", "#13090FFF", "#140910FF", "#150A11FF", "#160B13FF", "#170C14FF",
    "#180D16FF", "#190E17FF", "#1A0E19FF", "#1A0E19FF", "#1B0F1BFF", "#1C111CFF",
    "#1D111EFF", "#1E111FFF", "#1F1221FF", "#201322FF", "#211423FF", "#221425FF",
    "#231526FF", "#241628FF", "#251729FF", "#26172BFF", "#27182DFF", "#28192EFF",
    "#291930FF", "#291A31FF", "#2A1B33FF", "#2B1C35FF", "#2C1C36FF", "#2D1D38FF",
    "#2E1E39FF", "#2E1E3AFF", "#2F1F3DFF", "#30203EFF", "#31213FFF", "#312141FF",
    "#312143FF", "#332344FF", "#342346FF", "#342547FF", "#342549FF", "#35254BFF",
    "#35264CFF", "#36274EFF", "#372850FF", "#372852FF", "#382953FF", "#382A54FF",
    "#392B56FF", "#3A2C58FF", "#3A2C59FF", "#3B2D5BFF", "#3B2E5DFF", "#3B2F5FFF",
    "#3C3060FF", "#3C3162FF", "#3D3164FF", "#3D3266FF", "#3E3367FF", "#3E3469FF",
    "#3E356BFF", "#3F366CFF", "#3F366EFF", "#3F3770FF", "#403871FF", "#403973FF",
    "#403A75FF", "#403B77FF", "#403B78FF", "#403C7AFF", "#413D7CFF", "#413E7EFF",
    "#413E7FFF", "#413F80FF", "#414083FF", "#414184FF", "#414285FF", "#414387FF",
    "#414488FF", "#40468AFF", "#40478BFF", "#40488DFF", "#40498EFF", "#3F4A8FFF",
    "#3F4B90FF", "#3F4C92FF", "#3E4D93FF", "#3E4F94FF", "#3E5095FF", "#3D5195FF",
    "#3D5296FF", "#3C5397FF", "#3C5498FF", "#3B5698FF", "#3B5798FF", "#3B589AFF",
    "#3A589AFF", "#3A5A9AFF", "#3A5C9BFF", "#3A5C9BFF", "#395D9CFF", "#395E9CFF",
    "#38609CFF", "#38619DFF", "#38629DFF", "#38639DFF", "#37649EFF", "#37659EFF",
    "#37669EFF", "#37689FFF", "#36699FFF", "#366A9FFF", "#366B9FFF", "#366CA0FF",
    "#366DA0FF", "#366FA0FF", "#3670A0FF", "#3671A0FF", "#3572A1FF", "#3573A1FF",
    "#3574A1FF", "#3575A1FF", "#3576A2FF", "#3577A2FF", "#3579A2FF", "#357AA2FF",
    "#357BA2FF", "#357BA3FF", "#357CA3FF", "#357DA3FF", "#357EA4FF", "#347FA4FF",
    "#3481A4FF", "#3482A4FF", "#3483A5FF", "#3484A5FF", "#3485A5FF", "#3486A5FF",
    "#3487A6FF", "#3488A6FF", "#3489A6FF", "#348BA6FF", "#348CA7FF", "#348DA7FF",
    "#348EA7FF", "#348FA7FF", "#3490A8FF", "#3491A8FF", "#3492A8FF", "#3493A8FF",
    "#3494A9FF", "#3496A9FF", "#3497A9FF", "#3498A9FF", "#3499AAFF", "#349AAAFF",
    "#349BAAFF", "#359BAAFF", "#359DAAFF", "#359EAAFF", "#359FABFF", "#35A0ABFF",
    "#35A1ABFF", "#36A2ABFF", "#36A3ABFF", "#36A4ABFF", "#37A5ACFF", "#37A6ACFF",
    "#37A8ACFF", "#38A9ACFF", "#38AAACFF", "#39ABACFF", "#39ACACFF", "#3AADACFF",
    "#3AAEADFF", "#3BAFADFF", "#3CB1ADFF", "#3CB2ADFF", "#3DB3ADFF", "#3EB4ADFF",
    "#3FB5ADFF", "#3FB6ADFF", "#40B7ADFF", "#41B8ADFF", "#42B9ADFF", "#42B9ADFF",
    "#43BBADFF", "#44BDADFF", "#45BDADFF", "#46BEADFF", "#47BFADFF", "#48C0ADFF",
    "#49C1ADFF", "#4BC2ADFF", "#4CC3ADFF", "#4DC4ADFF", "#4FC5ADFF", "#50C6ADFF",
    "#52C7ADFF", "#53C9ADFF", "#55CAADFF", "#57CBADFF", "#59CCADFF", "#5BCDADFF",
    "#5ECDADFF", "#60CEACFF", "#61CFACFF", "#64D0ADFF", "#67D1ADFF", "#69D2ADFF",
    "#6CD3ADFF", "#6FD4ADFF", "#72D4ADFF", "#75D4AEFF", "#78D6AEFF", "#7AD6AEFF",
    "#7DD6AFFF", "#80D7AFFF", "#83D8B0FF", "#86D9B1FF", "#89D9B1FF", "#8CDAB2FF",
    "#8FDBB3FF", "#92DBB4FF", "#94DCB5FF", "#96DDB5FF", "#99DDB6FF", "#9CDEB7FF",
    "#9EDFB8FF", "#A1DFB9FF", "#A4E0BBFF", "#A6E1BCFF", "#A9E1BDFF", "#ABE2BEFF",
    "#ADE3C0FF", "#B0E4C1FF", "#B1E4C2FF", "#B4E5C3FF", "#B6E6C5FF", "#B8E6C6FF",
    "#BAE7C8FF", "#BDE8C9FF", "#BFE9CBFF", "#C1E9CDFF", "#C3E9CEFF", "#C5EAD0FF",
    "#C7EBD1FF", "#C9ECD3FF", "#CBEDD5FF", "#CDEDD6FF", "#CFEED7FF", "#D0EFDAFF",
    "#D2F0DBFF", "#D4F1DCFF", "#D6F1DEFF", "#D8F2E0FF", "#DAF3E1FF", "#DCF4E3FF",
    "#DEF5E5FF"
  ),
  "colors_continuous_mako"
)
#' @rdname colors_continuous_viridis
#' @export
colors_continuous_turbo <- new_color_scheme(
  # Colors of viridisLite::turbo(265)
  # fmt: skip
  c(
    "#30123BFF", "#321543FF", "#33184AFF", "#341B50FF", "#351E57FF", "#36205EFF",
    "#372365FF", "#38266BFF", "#392971FF", "#3A2C77FF", "#3B2E7EFF", "#3C3184FF",
    "#3D3489FF", "#3E378EFF", "#3F3A94FF", "#3F3D99FF", "#3F3F9FFF", "#4141A4FF",
    "#4144A9FF", "#4147AEFF", "#424AB2FF", "#424CB6FF", "#434FBBFF", "#4452C0FF",
    "#4454C4FF", "#4456C8FF", "#4559CBFF", "#455CCFFF", "#455ED3FF", "#4661D6FF",
    "#4664DAFF", "#4666DDFF", "#4669E0FF", "#466BE3FF", "#476DE6FF", "#4771E9FF",
    "#4772EAFF", "#4775EDFF", "#4777EFFF", "#477AF1FF", "#467CF3FF", "#467FF5FF",
    "#4681F7FF", "#4684F9FF", "#4686FBFF", "#4688FBFF", "#458BFCFF", "#458DFDFF",
    "#4490FEFF", "#4392FEFF", "#4295FFFF", "#4197FFFF", "#409AFFFF", "#3E9CFEFF",
    "#3D9EFEFF", "#3BA0FDFF", "#3AA3FCFF", "#38A5FBFF", "#37A8FAFF", "#35ABF8FF",
    "#33ADF7FF", "#31AFF5FF", "#2FB2F4FF", "#2EB4F2FF", "#2CB7F0FF", "#2AB9EFFF",
    "#28BBECFF", "#27BEE9FF", "#26BFE8FF", "#24C2E5FF", "#22C4E3FF", "#21C6E0FF",
    "#1FC8DEFF", "#1FCADBFF", "#1DCCD9FF", "#1BCED7FF", "#1BD1D4FF", "#1AD3D1FF",
    "#1AD4CFFF", "#19D6CCFF", "#18D8C9FF", "#18D9C7FF", "#18DBC4FF", "#18DDC2FF",
    "#18DEC0FF", "#18E0BDFF", "#19E2BBFF", "#19E3B9FF", "#1AE4B6FF", "#1CE6B4FF",
    "#1DE7B2FF", "#1FE9AFFF", "#20EAACFF", "#22EBAAFF", "#24ECA8FF", "#26EEA5FF",
    "#29EFA2FF", "#2BF09FFF", "#2EF19CFF", "#31F299FF", "#34F396FF", "#37F492FF",
    "#3AF590FF", "#3DF58CFF", "#41F689FF", "#44F886FF", "#47F882FF", "#4BF87FFF",
    "#4FF97CFF", "#53FA79FF", "#56FA75FF", "#5AFB72FF", "#5EFC6EFF", "#62FC6CFF",
    "#65FD69FF", "#69FD66FF", "#6DFE62FF", "#71FE5FFF", "#75FE5CFF", "#79FE59FF",
    "#7DFF56FF", "#80FF53FF", "#83FF51FF", "#87FF4FFF", "#8AFF4CFF", "#8EFF49FF",
    "#91FF48FF", "#95FE45FF", "#98FE43FF", "#9BFE41FF", "#9EFD3FFF", "#A0FD3EFF",
    "#A2FC3CFF", "#A6FC3BFF", "#A8FC39FF", "#AAFB39FF", "#ADFB38FF", "#B0FA37FF",
    "#B2F936FF", "#B5F836FF", "#B7F735FF", "#BAF635FF", "#BCF534FF", "#BEF434FF",
    "#C1F334FF", "#C3F134FF", "#C6F034FF", "#C8EF34FF", "#CBED34FF", "#CDEC34FF",
    "#D0EA34FF", "#D2E935FF", "#D4E735FF", "#D6E535FF", "#D9E436FF", "#DAE336FF",
    "#DCE137FF", "#DEDF37FF", "#E0DE37FF", "#E2DC38FF", "#E4DA38FF", "#E6D838FF",
    "#E8D639FF", "#EAD439FF", "#EBD239FF", "#EDD03AFF", "#EECE3AFF", "#F0CC3AFF",
    "#F1CA3AFF", "#F2C93AFF", "#F4C73AFF", "#F5C53AFF", "#F6C33AFF", "#F7C13AFF",
    "#F8BE39FF", "#F9BC39FF", "#FABA39FF", "#FBB838FF", "#FBB637FF", "#FCB336FF",
    "#FCB136FF", "#FDAE35FF", "#FDAC34FF", "#FEAA33FF", "#FEA832FF", "#FEA531FF",
    "#FEA230FF", "#FE9F2FFF", "#FE9C2EFF", "#FE9A2CFF", "#FE982CFF", "#FE952AFF",
    "#FE922AFF", "#FE8F28FF", "#FD8C26FF", "#FD8926FF", "#FC8624FF", "#FC8323FF",
    "#FB8022FF", "#FB7D21FF", "#FA7A1FFF", "#F9781EFF", "#F9751DFF", "#F8721CFF",
    "#F76F1AFF", "#F66C19FF", "#F56918FF", "#F46617FF", "#F36315FF", "#F26014FF",
    "#F15D13FF", "#F05B12FF", "#EF5911FF", "#ED5610FF", "#EC540FFF", "#EB510EFF",
    "#EA4F0DFF", "#E94C0CFF", "#E74A0CFF", "#E6480CFF", "#E4460AFF", "#E3440AFF",
    "#E2420AFF", "#E04008FF", "#DE3E08FF", "#DD3C08FF", "#DC3A07FF", "#D93807FF",
    "#D83706FF", "#D63506FF", "#D43305FF", "#D23105FF", "#D02F05FF", "#CE2D04FF",
    "#CC2B04FF", "#CA2A04FF", "#C82803FF", "#C52603FF", "#C32503FF", "#C12302FF",
    "#BE2102FF", "#BC2002FF", "#BA1E02FF", "#B81D02FF", "#B51C01FF", "#B31A01FF",
    "#B01901FF", "#AD1701FF", "#AA1701FF", "#A81501FF", "#A61301FF", "#A31301FF",
    "#A01101FF", "#9D1001FF", "#9A0F01FF", "#970E01FF", "#940C01FF", "#910B01FF",
    "#8D0A01FF", "#8B0902FF", "#880802FF", "#850702FF", "#810602FF", "#7E0502FF",
    "#7A0403FF"
  ),
  "colors_continuous_turbo"
)
#' @rdname colors_continuous_viridis
#' @export
colors_continuous_bluepinkyellow <- new_color_scheme(
  c(
    "#00034D",
    "#000F9F",
    "#001CEF",
    "#241EF5",
    "#5823F6",
    "#A033E0",
    "#E85AB1",
    "#F1907C",
    "#F4AF63",
    "#FCE552",
    "#FFFB6D"
  ),
  "colors_continuous_bluepinkyellow"
)


#' Diverging color schemes
#'
#' For more information about the use of color schemes in tidyplots, check out this article:
#' [Color schemes](https://jbengler.github.io/tidyplots/articles/Color-schemes.html)
#'
#' @details
#' Color schemes can be conveniently previewed by using the print method of the
#' `tidycolor` class. This will send a html preview to the RStudio Viewer pane.
#'
#' ```{r eval=FALSE}
#' colors_diverging_blue2red
#' ```
#' ```{r echo=FALSE}
#' print(colors_diverging_blue2red, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_diverging_blue2brown
#' ```
#' ```{r echo=FALSE}
#' print(colors_diverging_blue2brown, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_diverging_BuRd
#' ```
#' ```{r echo=FALSE}
#' print(colors_diverging_BuRd, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_diverging_BuYlRd
#' ```
#' ```{r echo=FALSE}
#' print(colors_diverging_BuYlRd, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_diverging_spectral
#' ```
#' ```{r echo=FALSE}
#' print(colors_diverging_spectral, return_html = TRUE)
#' ```
#' ```{r eval=FALSE}
#' colors_diverging_icefire
#' ```
#' ```{r echo=FALSE}
#' print(colors_diverging_icefire, return_html = TRUE)
#' ```
#'
#' @md
#' @export
colors_diverging_blue2red <- new_color_scheme(
  grDevices::colorRampPalette(c("#0000FF", "#FFFFFF", "#FF0000"))(17),
  "colors_diverging_blue2red"
)
#' @rdname colors_diverging_blue2red
#' @export
colors_diverging_blue2brown <- new_color_scheme(
  c(
    "#1961A5",
    "#2671B5",
    "#2D80BF",
    "#268CC9",
    "#119DD8",
    "#00B2EB",
    "#66C5EF",
    "#C4E5F8",
    "#FEFCF6",
    "#FDEEB8",
    "#FCDD67",
    "#F6C445",
    "#E78B43",
    "#DD5642",
    "#DB3E34",
    "#CA3632",
    "#B3322E"
  ),
  "colors_diverging_blue2brown"
)
#' @rdname colors_diverging_blue2red
#' @export
colors_diverging_BuRd <- new_color_scheme(
  # Colors of RColorBrewer::brewer.pal("RdBu", n = 11)
  # fmt: skip
  c(
    "#67001F", "#B2182B", "#D6604D", "#F4A582", "#FDDBC7", "#F7F7F7",
    "#D1E5F0", "#92C5DE", "#4393C3", "#2166AC", "#053061"
  ),
  "colors_diverging_BuRd",
  reverse = TRUE
)
#' @rdname colors_diverging_blue2red
#' @export
colors_diverging_BuYlRd <- new_color_scheme(
  # Colors of RColorBrewer::brewer.pal("RdYlBu", n = 11)
  # fmt: skip
  c(
    "#A50026", "#D73027", "#F46D43", "#FDAE61", "#FEE090", "#FFFFBF",
    "#E0F3F8", "#ABD9E9", "#74ADD1", "#4575B4", "#313695"
  ),
  "colors_diverging_BuYlRd",
  reverse = TRUE
)
#' @rdname colors_diverging_blue2red
#' @export
colors_diverging_spectral <- new_color_scheme(
  c(
    '#a20643',
    '#a90d45',
    '#ad1246',
    '#b41947',
    '#ba2049',
    '#be254a',
    '#c52c4b',
    '#cb334d',
    '#d0384e',
    '#d63f4f',
    '#d9444d',
    '#dc484c',
    '#df4e4b',
    '#e2514a',
    '#e55749',
    '#e95c47',
    '#eb6046',
    '#ef6645',
    '#f36b43',
    '#f47044',
    '#f57748',
    '#f67f4b',
    '#f7844e',
    '#f88c51',
    '#f99153',
    '#fa9857',
    '#fba05b',
    '#fca55d',
    '#fdad60',
    '#fdb365',
    '#fdb768',
    '#fdbd6d',
    '#fdc372',
    '#fdc776',
    '#fecc7b',
    '#fed27f',
    '#fed683',
    '#fedc88',
    '#fee08b',
    '#fee491',
    '#fee797',
    '#feea9b',
    '#feeda1',
    '#fff1a8',
    '#fff3ac',
    '#fff7b2',
    '#fffbb8',
    '#fffdbc',
    '#fefebd',
    '#fcfeba',
    '#f9fcb5',
    '#f6fbb0',
    '#f4faad',
    '#f1f9a9',
    '#eef8a4',
    '#ecf7a1',
    '#e9f69d',
    '#e6f598',
    '#e1f399',
    '#daf09a',
    '#d6ee9b',
    '#cfec9d',
    '#c8e99e',
    '#c3e79f',
    '#bce4a0',
    '#b5e1a2',
    '#b1dfa3',
    '#aadca4',
    '#a2d9a4',
    '#9cd7a4',
    '#94d4a4',
    '#8cd1a4',
    '#86cfa5',
    '#7ecca5',
    '#79c9a5',
    '#71c6a5',
    '#69c3a5',
    '#64c0a6',
    '#5eb9a9',
    '#58b2ac',
    '#54aead',
    '#4ea7b0',
    '#47a0b3',
    '#439bb5',
    '#3d95b8',
    '#3990ba',
    '#3389bd',
    '#3682ba',
    '#3a7eb8',
    '#3f77b5',
    '#4471b2',
    '#486cb0',
    '#4d65ad',
    '#525fa9',
    '#555aa7',
    '#5b53a4'
  ),
  "colors_diverging_spectral",
  reverse = TRUE
)
#' @rdname colors_diverging_blue2red
#' @export
colors_diverging_icefire <- new_color_scheme(
  c(
    '#b7e3d9',
    '#afddd7',
    '#a9d9d6',
    '#a1d3d4',
    '#98cdd2',
    '#93cad1',
    '#8ac4d0',
    '#81bfcf',
    '#7bbbce',
    '#72b6ce',
    '#68b0cd',
    '#63adcd',
    '#5aa7cd',
    '#55a3cd',
    '#4e9ecd',
    '#4798ce',
    '#4394ce',
    '#3e8ecf',
    '#3987cf',
    '#3783d0',
    '#377cd0',
    '#3975cf',
    '#3b71cd',
    '#3f69c9',
    '#4265c5',
    '#465ebe',
    '#4858b6',
    '#4954b0',
    '#4a4fa5',
    '#494a9a',
    '#474792',
    '#454386',
    '#42407b',
    '#3f3d74',
    '#3c3a69',
    '#38365f',
    '#363459',
    '#323050',
    '#302e4a',
    '#2c2b42',
    '#29283b',
    '#272636',
    '#242430',
    '#22222b',
    '#212028',
    '#201f24',
    '#1f1e21',
    '#1f1e1f',
    '#201e1e',
    '#221e1e',
    '#261e1f',
    '#2a1e20',
    '#2d1f21',
    '#332023',
    '#392126',
    '#3d2228',
    '#43232a',
    '#4a252e',
    '#4f2630',
    '#572833',
    '#5c2935',
    '#642a38',
    '#6d2b3b',
    '#722c3d',
    '#7b2d40',
    '#842d42',
    '#8a2e43',
    '#932e44',
    '#9c2f45',
    '#a22f44',
    '#ab3043',
    '#b33341',
    '#b93540',
    '#c0393d',
    '#c53c3c',
    '#cc4139',
    '#d24737',
    '#d54b35',
    '#da5334',
    '#df5a33',
    '#e25f33',
    '#e66734',
    '#e96f36',
    '#eb753a',
    '#ed7e40',
    '#ef8445',
    '#f18c4e',
    '#f29558',
    '#f39a5f',
    '#f5a36a',
    '#f7ab75',
    '#f8b07c',
    '#fab887',
    '#fbc192',
    '#fcc69a',
    '#fecea5'
  ),
  "colors_diverging_icefire"
)


# not exported
downsample_vector <- function(
  x,
  n,
  downsample = c("evenly", "first", "last", "middle")
) {
  if (length(x) <= n) {
    return(x)
  }
  downsample <- match.arg(downsample)
  if (downsample == "evenly") {
    by <- (length(x) / (n - 1)) - (1 / (n - 1))
    i <- floor(cumsum(c(1, rep(by, n - 1))))
    x[i]
  } else if (downsample == "first") {
    x[1:n]
  } else if (downsample == "last") {
    x[(length(x) - n + 1):length(x)]
  } else {
    start_index <- ceiling((length(x) - n) / 2) + 1
    end_index <- start_index + n - 1
    x[start_index:end_index]
  }
}

# downsample_vector(1:11, 6, downsample = "evenly")
# downsample_vector(1:11, 6, downsample = "first")
# downsample_vector(1:11, 6, downsample = "last")
# downsample_vector(1:11, 6, downsample = "middle")
# downsample_vector(1:5, 4, downsample = "evenly")
# downsample_vector(1:5, 4, downsample = "first")
# downsample_vector(1:5, 4, downsample = "last")
# downsample_vector(1:5, 4, downsample = "middle")

generate_html <- function(x, max_colors) {
  name <- attr(x, "tidycolor.name")
  size <- length(x)
  downsampled <- FALSE
  downsample_text <- ""

  if (length(x) > max_colors) {
    downsampled <- TRUE
    downsample_text <- paste0(", downsampled to ", max_colors, " colors")
    x <- downsample_vector(x, max_colors)
  }

  color_bar <- color_vector <- paste0(
    "<span style='background-color:",
    x,
    "; display: inline-block; width:30px; height:20px;'></span>",
    collapse = ""
  )
  color_vector <- paste0(
    "<span style='background-color:",
    x,
    "; display: inline-block; padding: 2px 10px 2px 10px;'>\"",
    x,
    "\"</span>",
    collapse = ","
  )

  paste0(
    "<div style=\"margin-top: 60px; margin-bottom: 60px;\"><h4 style=\"font-family: 'Courier New', monospace;\">",
    name,
    "</h4><small style=\"font-family: 'Courier New', monospace;\">A tidyplots color scheme with ",
    size,
    " colors",
    downsample_text,
    ".</small><br>",
    color_bar,
    "<br><span style=\"font-family: 'Courier New', monospace;\">c(<br>",
    color_vector,
    ")</span></div>"
  )
}

print_tidycolor <- function(x, max_colors, return_html = FALSE) {
  # cli::cli_alert_info(paste0("A tidyplots color scheme with ",length(x) ," colors."))

  viewer <- getOption("viewer")
  if (!is.null(viewer) || return_html) {
    inner_html <- generate_html(x = x, max_colors = max_colors)
    if (return_html) {
      # As htmltools::HTML(), with an own class for the knitr method below
      return(structure(
        inner_html,
        html = TRUE,
        class = c("tidycolor_html", "html", "character")
      ))
    }

    tempDir <- tempfile()
    dir.create(tempDir)
    htmlFile <- file.path(tempDir, "index.html")
    html <- paste0(
      "
    <html><body>",
      inner_html,
      "</body></html>"
    )

    writeLines(html, htmlFile)
    viewer(htmlFile)
    # cli::cli_alert_success("A preview was send to the RStudio viewer pane.")
  } else {
    print(as.character(x))
  }
}

# Shows the preview as HTML in knitr documents and help pages, also when
# htmltools is not loaded. The comments keep pandoc from changing the HTML.
#' @exportS3Method knitr::knit_print
knit_print.tidycolor_html <- function(x, ...) {
  knitr::asis_output(paste0(
    "<!--html_preserve-->",
    as.character(x),
    "<!--/html_preserve-->"
  ))
}

strip_tidycolor_class <- function(x) {
  class(x) <- class(x)[class(x) != "tidycolor"]
  attr(x, "tidycolor.name") <- NULL
  x
}
