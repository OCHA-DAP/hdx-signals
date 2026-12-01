box::use(glue)

box::use(src/email/components/missing[missing_text])

#' Add image block
#'
#' Add image block in the Mailchimp template style. `src` link, `alt` text,
#' and captions can be passed in as parameters. If `src` is missing, returns
#' empty text.
#'
#' @param src Source image URL
#' @param alt Alternative image text
#' @param caption Caption text
#' @param img_width Width of the image. By default the width of the email
#'     minus the side padding of its text blocks, which the image block
#'     shares so images line up with the text.
#'
#' @returns Full image block HTML
#'
#' @export
add_image <- function(src, alt = "", caption = "", img_width = "612px") {
  if (missing_text(src)) {
    ""
  } else {
    glue$glue(
      # nolint start
      '
<tr>
    <td style="padding:10px 24px;text-align:center;" class="mceBlockContainer" valign="top">
        <span class="mceImageBorder" style="border:0;vertical-align:top;margin:0;">
            <img
                style="width:{img_width};height:auto;max-width:100% !important;display:block"
                alt="{alt}"
                src="{src}"
                class="mceImage" />
                <figcaption>{caption}</figcaption>
        </span>
    </td>
</tr>
      '
      # nolint end
    )
  }
}
