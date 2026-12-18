## Email

### Components

Emails are constructed from a base template,
[`hdx_signals_template.html`](components/hdx_signals_template.html).
This template has `{glue}` strings within them where the body of the email can
be inserted, link to the banner image, and campaign URL. The body for the
template is created with the `components` scripts, including various
blocks of HTML for images, text, banners and other content. All of the content
that is used comes from the campaign content generated and stored in the signals
dataset.

To ensure that content is only seen by subscribers, we also wrap a lot of
content in conditional merge logic that is a specific Mailchimp code that
allows us to show email content only to interested subscribers. Read more
on the [Mailchimp webpage](https://mailchimp.com/help/use-conditional-merge-tag-blocks/).

### Mailchimp

**Segmentation**

Segmentation is how we select recipients of emails. The primary function used
for campaign generation is [`custom_segmentation.R`](mailchimp/custom_segmentation.R). It
is used to identify subscribers to the Mailchimp Signals audience, and for every
campaign, calculate who should receive email alerts. This is done by extracting
the Mailchimp audience data and manually calculating all subscribers interested
in any location ISO3 in the campaign and the specific indicator. This is manually
done because the Mailchimp API does not allow complex logical combinations, so
it's not possible to create segments through Mailchimp logic.

In a dry run (`HS_DRY_RUN` is `TRUE`), only subscribers that also have the
`hdx-signals-test` tag in Mailchimp are kept, so test campaigns never reach the
public audience. The tag is added to a contact by hand in Mailchimp.

Most indicators are on the sign-up form, and their subscribers are found through
the interest in the `mc_interest` column of `input/indicator_mapping.parquet`.
An indicator that is not on the form has `mc_interest` missing, and its
recipients are the contacts given the tag in the `mc_tag` column by hand.

**`_archive` and `_email` campaigns**

Every signal creates two campaigns (and two templates) in Mailchimp, named the
same except for the suffix. They are built in
[`create_campaigns.R`](../signals/create_campaigns.R).

| | `_archive` | `_email` |
|---|---|---|
| Sent to | Only the HDX Signals address (`HS_EMAIL`), through the `hdx-signals-archive` segment | The subscribers, through the custom segment above |
| Content | All locations, shown to everyone | Wrapped in conditional merge tags, so each subscriber only sees their locations |
| Purpose | Gives the signal a public URL: the one previewed in triage, linked from the email and stored as `campaign_url_archive` | The alert subscribers receive |
| Created | Always | Not when `HS_FIRST_RUN` is `TRUE`, nor when the indicator only emails locations with a Humanitarian Response Plan and none is alerting |

A Mailchimp campaign URL only works once the campaign is sent, which is why the
`_archive` campaign is sent to our own address, before the `_email` one.

This is not the same thing as the `ARCHIVE` command of
[`triage_signals.R`](../signals/triage_signals.R). That command deletes the
`_email` campaign and sends the `_archive` one, so the signal is recorded in
`output/signals.parquet` with a working URL without subscribers being emailed.

**Other utilities**

Other scripts are designed to help us load up content into Mailchimp and delete
it when necessary. We store all content in folders for specific indicators,
with the folder name in `input/indicator_mapping.parquet`. These are actually 3
separate folders on the Mailchimp system to store files, templates, and campaigns,
they just have the same name for the same dataset.
