# Bundled schema provenance

This file is generated in sitemapr's source repository, by the script
`data-raw/schemas/build-schemas.R`, which the installed package doesn't
have: <https://gitlab.com/bart-turczynski/sitemapr>.

Built: 2026-12-28

All bundled schemas are clean-room **sitemapr-authored** and ship under the
package license (MIT). Each expresses the element model of a public protocol
(Sitemap Protocol 0.9, or a Google sitemap extension) -- element names, types,
cardinalities, enumerations, and patterns are the protocol's functional facts,
not copied schema text -- so none carries third-party copyright. The `Models`
column links the public spec each schema implements.

| File | Namespace | Role | Models | sha256 |
|---|---|---|---|---|
| `sitemap.xsd` | `http://www.sitemaps.org/schemas/sitemap/0.9` | core urlset (Sitemap Protocol 0.9) | https://www.sitemaps.org/protocol.html | `6b0fe13c5c97fe3e8f40393cb6153096de2dad31335de7da1badce97d8654649` |
| `siteindex.xsd` | `http://www.sitemaps.org/schemas/sitemap/0.9` | sitemapindex (Sitemap Protocol 0.9) | https://www.sitemaps.org/protocol.html | `81675c12ed3ceace002124ff8ed06b916f43af0b626b2f7d5fe272227caff24b` |
| `sitemap-image.xsd` | `http://www.google.com/schemas/sitemap-image/1.1` | image extension 1.1 | https://developers.google.com/search/docs/crawling-indexing/sitemaps/image-sitemaps | `f74abeae640b4130882afd5dc1c4ef27e30887a50b9cc855e73f3baddd823500` |
| `sitemap-video.xsd` | `http://www.google.com/schemas/sitemap-video/1.1` | video extension 1.1 | https://developers.google.com/search/docs/crawling-indexing/sitemaps/video-sitemaps | `c4b99c38d024c8889a0441949b7e37dd4223e4f2a29a1e1613c0cc9d17153fcf` |
| `sitemap-news.xsd` | `http://www.google.com/schemas/sitemap-news/0.9` | news extension 0.9 | https://developers.google.com/search/docs/crawling-indexing/sitemaps/news-sitemap | `91d9c1dc23afe0f024f0a9b6e39fac168ab619f23517094104d58f38e8ad0f22` |
| `sitemap-pagemap.xsd` | `http://www.google.com/schemas/sitemap-pagemap/1.0` | PageMap extension 1.0 | https://developers.google.com/custom-search/docs/structured_data | `0613740f5daf5f6f18bba8c544e02743fead0066544679e6341c6cfa2482bbd1` |
| `xhtml-hreflang.xsd` | `http://www.w3.org/1999/xhtml` | minimal xhtml:link element for hreflang alternates | https://developers.google.com/search/docs/specialty/international/localized-versions | `4a4a3bd8846b885a6d7100f9b34ada471e1313a24e7fde26ff27eea86eeb3da4` |

## Terms

- `sitemap.xsd` — sitemapr-authored, clean-room; covered by the sitemapr package license (MIT).
- `siteindex.xsd` — sitemapr-authored, clean-room; covered by the sitemapr package license (MIT).
- `sitemap-image.xsd` — sitemapr-authored, clean-room; covered by the sitemapr package license (MIT).
- `sitemap-video.xsd` — sitemapr-authored, clean-room; covered by the sitemapr package license (MIT).
- `sitemap-news.xsd` — sitemapr-authored, clean-room; covered by the sitemapr package license (MIT).
- `sitemap-pagemap.xsd` — sitemapr-authored, clean-room; covered by the sitemapr package license (MIT).
- `xhtml-hreflang.xsd` — sitemapr-authored, clean-room; covered by the sitemapr package license (MIT).

## Notes

- Behavioral equivalence with the canonical upstream XSDs (sitemaps.org,
  Google) is verified there by `data-raw/schemas/check-parity.R`, a
  dev-only oracle that needs the network and never runs in CI. The upstream
  XSDs are not redistributed: the Google schemas are `Copyright Google Inc.`
  (All Rights Reserved) and the sitemaps.org schemas are CC BY-SA 2.5; authoring
  our own avoids importing either license into this MIT package.
- Google withdrew the mobile sitemap extension; `sitemap-mobile/1.0` is no
  longer published upstream and is intentionally not modeled.
- All schemas are XSD 1.0 (libxml2 / `xml2::xml_validate`). XSD 1.1 is out of
  scope; sitemapr checks the rules beyond XSD 1.0 itself.
