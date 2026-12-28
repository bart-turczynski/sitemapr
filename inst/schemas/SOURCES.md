# Bundled schema provenance

This file is generated in sitemapr's source repository, by the script
`data-raw/schemas/build-schemas.R`, which the installed package doesn't
have: <https://gitlab.com/bart-turczynski/sitemapr>.

Built: 2026-12-28

The rules follow the public schemas of sitemaps.org and Google, so that
sitemapr checks the same things. The documentation in these files was written
for sitemapr. In six files the elements, attributes, type names and their
order are those of the public file that "Rules and terms" names. The seventh,
`xhtml-hreflang.xsd`, has no public original: it was written for sitemapr.

The `Models` column links the documentation of what each schema describes.

| File | Namespace | Role | Models | sha256 |
|---|---|---|---|---|
| `sitemap.xsd` | `http://www.sitemaps.org/schemas/sitemap/0.9` | core urlset (Sitemap Protocol 0.9) | https://www.sitemaps.org/protocol.html | `5bb5acfabe30948f4a8faebb6067b9d0c4b16d175ab2526b4cd99f9ebc1a1ed5` |
| `siteindex.xsd` | `http://www.sitemaps.org/schemas/sitemap/0.9` | sitemapindex (Sitemap Protocol 0.9) | https://www.sitemaps.org/protocol.html | `32010de62b21dea9168f64963a13c007e71ecd98e171c8fa1283a1663cca73cd` |
| `sitemap-image.xsd` | `http://www.google.com/schemas/sitemap-image/1.1` | image extension 1.1 | https://developers.google.com/search/docs/crawling-indexing/sitemaps/image-sitemaps | `d3c9a30e5382aef1e1449844685891ca5a22e5af00f399fe37d9df11057c04f2` |
| `sitemap-video.xsd` | `http://www.google.com/schemas/sitemap-video/1.1` | video extension 1.1 | https://developers.google.com/search/docs/crawling-indexing/sitemaps/video-sitemaps | `ab9c1aecb2f47900baf83b16bd8290a6683b85c0f05bc6566dfc4b25849cb16c` |
| `sitemap-news.xsd` | `http://www.google.com/schemas/sitemap-news/0.9` | news extension 0.9 | https://developers.google.com/search/docs/crawling-indexing/sitemaps/news-sitemap | `0d518fda3ee09d8c4cde4a6de18435b18a4e20fee78d79869ceaa11fa941e5d4` |
| `sitemap-pagemap.xsd` | `http://www.google.com/schemas/sitemap-pagemap/1.0` | PageMap extension 1.0 | https://developers.google.com/custom-search/docs/structured_data | `38c57588aa240e0ce8a1823a73f49d65d9496f732a7c929fb12cf829c772150e` |
| `xhtml-hreflang.xsd` | `http://www.w3.org/1999/xhtml` | minimal xhtml:link element for hreflang alternates | https://developers.google.com/search/docs/specialty/international/localized-versions | `4a4a3bd8846b885a6d7100f9b34ada471e1313a24e7fde26ff27eea86eeb3da4` |

## Rules and terms

- `sitemap.xsd`: <https://www.sitemaps.org/schemas/sitemap/0.9/sitemap.xsd>; sitemaps.org has its protocol specification under the Creative Commons Attribution-ShareAlike License 2.5 (<https://www.sitemaps.org/terms.html>).
- `siteindex.xsd`: <https://www.sitemaps.org/schemas/sitemap/0.9/siteindex.xsd>; sitemaps.org has its protocol specification under the Creative Commons Attribution-ShareAlike License 2.5 (<https://www.sitemaps.org/terms.html>).
- `sitemap-image.xsd`: <https://www.google.com/schemas/sitemap-image/1.1/sitemap-image.xsd>; the file says "Copyright 2010 Google Inc. All Rights Reserved."
- `sitemap-video.xsd`: <https://www.google.com/schemas/sitemap-video/1.1/sitemap-video.xsd>; the file says "Copyright 2010 Google Inc. All Rights Reserved."
- `sitemap-news.xsd`: <https://www.google.com/schemas/sitemap-news/0.9/sitemap-news.xsd>; the file says "Copyright 2010 Google Inc. All Rights Reserved."
- `sitemap-pagemap.xsd`: <https://www.google.com/schemas/sitemap-pagemap/1.0/sitemap-pagemap.xsd>; the file says "Copyright 2011 Google Inc. All Rights Reserved."
- `xhtml-hreflang.xsd`: no public original; written for sitemapr.

sitemapr's own license (MIT) is for what was written for sitemapr: the
documentation in the six files, and `xhtml-hreflang.xsd`.

## Notes

- `data-raw/schemas/check-parity.R` in the source repository checks that the
  bundled and the public schemas accept and reject the same documents. It
  needs the network, so it doesn't run in CI.
- Google withdrew the mobile sitemap extension; `sitemap-mobile/1.0` is no
  longer published upstream and is intentionally not modeled.
- All schemas are XSD 1.0 (libxml2 / `xml2::xml_validate`). XSD 1.1 is out of
  scope; sitemapr checks the rules beyond XSD 1.0 itself.
