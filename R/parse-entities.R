# Extension elements as nested lists (Layer C input; R/parse-xml.R).
#
# `xml2::as_list()` follows a reference to an entity into the declaration, and
# from there through every declaration after it. It gives the entity the values
# of the others too, takes time quadratic in the declarations, and never ends
# when one entity refers to another (#96). So a document that declares entities
# goes through expanded_list(), which gives the list that as_list() gives for
# the same document with each entity written out.
#
# Entities that multiply stay bounded. The parser refuses a document whose
# entities expand to more than a set multiple of its size (`HUGE` is never
# set), and refuses an entity that contains itself. Here each entity is
# converted once, whatever refers to it.

extension_lists <- function(root, els) {
  entities <- document_entities(root)
  if (is.null(entities)) {
    return(lapply(els, element_list))
  }
  lapply(els, expanded_list, entities = entities)
}

# xml2::as_list() makes an R name of each attribute, which R refuses over 10,000
# bytes. XML has no such limit, so the document is well-formed and cannot be
# read all the same.
element_list <- function(el) {
  catch_error(xml2::as_list(el), function(cnd) {
    abort_content(conditionMessage(cnd), cnd)
  })
}

abort_content <- function(message, cause = NULL) {
  abort(
    message,
    lines = TRUE,
    class = "sitemapr_xml_content_error",
    cause = cause
  )
}

# The same refusal where this file makes the R names. R counts the bytes of a
# name in the native encoding.
check_name_length <- function(names) {
  if (any(nchar(enc2native(names), type = "bytes") > 10000L)) {
    abort_content("variable names are limited to 10000 bytes")
  }
}

# The general entities a document declares, or NULL without a DTD: `decls`, the
# number of each by name in `at`, and in `pieces`, by that number, those
# converted so far, and in `tags` what entity_tags() found. The first
# declaration of a name counts (XML 1.0 §4.2), and the parser keeps no other.
document_entities <- function(root) {
  top <- xml2::xml_contents(xml2::xml_find_first(root, "/"))
  dtd <- top[xml2::xml_type(top) == "dtd"]
  if (length(dtd) == 0L) {
    return(NULL)
  }
  decls <- xml2::xml_contents(dtd[[1L]])
  decls <- decls[xml2::xml_type(decls) == "entity_decl"]
  # A parameter entity can share the name of a general one.
  decls <- decls[!grepl("^\\s*<!ENTITY\\s+%", as.character(decls))]
  list(
    decls = decls,
    at = entity_index(xml2::xml_name(decls)),
    pieces = new.env(parent = emptyenv()),
    tags = new.env(parent = emptyenv())
  )
}

# A function that gives the numbers of entities by name, NA for one not
# declared. R takes no variable name over 10,000 bytes, so long ones are
# compared instead.
entity_index <- function(declared) {
  short <- nchar(declared, "bytes") <= 1000L
  at <- as.list(which(short))
  names(at) <- declared[short]
  table <- list2env(at, parent = emptyenv(), size = max(29L, length(at)))
  function(name) {
    if (nchar(name, "bytes") > 1000L) {
      return(match(name, declared))
    }
    get0(name, envir = table, inherits = FALSE, ifnotfound = NA_integer_)
  }
}

# One element as xml2::as_list() gives it, its entities written out.
expanded_list <- function(node, entities) {
  pieces <- node_pieces(xml2::xml_contents(node), entities)
  out <- pieces$value
  if (any(nzchar(pieces$name))) {
    names(out) <- pieces$name
  }
  attributes(out) <- c(
    list(names = names(out)),
    list_attributes(xml2::xml_attrs(node))
  )
  out
}

# XML attributes as as_list() names them: one that R keeps for itself gets a
# leading dot. libxml2 2.9.14 puts an empty declaration of its prefix on
# an element in an entity's value, which reads as NA and is no attribute.
list_attributes <- function(attrs) {
  attrs <- attrs[!is.na(attrs)]
  check_name_length(names(attrs))
  own <- c("class", "comment", "dim", "dimnames", "names", "row.names", "tsp")
  at <- names(attrs) %in% own
  names(attrs)[at] <- paste0(".", names(attrs)[at])
  as.list(attrs)
}

# The members that `nodes` give a list: a `value` and a `name` each ("" unless
# an element), and whether it is plain `text`.
node_pieces <- function(nodes, entities) {
  type <- xml2::xml_type(nodes)
  name <- rep("", length(nodes))
  value <- as.list(sprintf("[ %s ]", type))
  chars <- type %in% c("text", "cdata")
  value[chars] <- as.list(xml2::xml_text(nodes[chars]))
  element <- type == "element"
  # An element in an entity's value keeps a prefix declared outside of it.
  name[element] <- sub("^.*:", "", xml2::xml_name(nodes[element]))
  value[element] <- lapply(nodes[element], expanded_list, entities = entities)
  pieces <- list(value = value, name = name, text = type == "text")
  refs <- which(type == "entity_ref")
  if (length(refs) == 0L) {
    return(pieces)
  }
  parts <- lapply(seq_along(nodes), function(i) lapply(pieces, `[`, i))
  parts[refs] <- lapply(
    xml2::xml_name(nodes[refs]),
    entity_pieces,
    entities = entities
  )
  join_text(list(
    value = do.call(c, lapply(parts, `[[`, "value")),
    name = unlist(lapply(parts, `[[`, "name")),
    text = unlist(lapply(parts, `[[`, "text"))
  ))
}

# The pieces of one entity's value. An external or undeclared entity has none.
entity_pieces <- function(name, entities) {
  at <- entities$at(name)
  if (is.na(at)) {
    return(list(value = list(), name = character(), text = logical()))
  }
  key <- as.character(at)
  known <- entities$pieces[[key]]
  if (is.null(known)) {
    nodes <- xml2::xml_contents(entities$decls[[at]])
    known <- node_pieces(nodes, entities)
    assign(key, known, envir = entities$pieces)
  }
  known
}

# Text next to text is one piece, as in a document without entities, and empty
# text is none. The parser drops the blanks between elements.
join_text <- function(pieces) {
  text <- pieces$text
  run <- cumsum(!(text & c(FALSE, text[-length(text)])))
  first <- !duplicated(run)
  value <- pieces$value[first]
  long <- which(tabulate(run) > 1L)
  value[long] <- lapply(
    split(pieces$value, run)[long],
    function(x) paste(unlist(x), collapse = "")
  )
  name <- pieces$name[first]
  text <- text[first]
  chars <- vapply(value[text], identity, character(1L))
  blank <- !grepl("[^ \t\r\n]", chars)
  drop <- text
  drop[text] <- if (any(nzchar(name)) && all(blank)) blank else !nzchar(chars)
  list(value = value[!drop], name = name[!drop], text = text[!drop])
}

# ---- elements that are not read ----------------------------------------------

# A query never goes into an entity, so an element written there, directly under
# the root or in an entry, is not read (#103). Extension elements are the
# exception: what they hold is written out above. Here is which nodes of `nodes`
# refer to an entity with such elements: a data frame of `owner`, the node, its
# first such `entity`, and a column for each of `tags`, by its name: whether one
# of them may hold an element of that tag. With `only`, a node counts just for
# the first tag.
hidden_elements <- function(nodes, entities, tags, only = FALSE) {
  inside <- xml2::xml_contents(nodes)
  at <- which(xml2::xml_type(inside) == "entity_ref")
  size <- xml2::xml_length(nodes, only_elements = FALSE)
  owner <- rep(seq_along(size), size)[at]
  entity <- xml2::xml_name(inside[at])
  names <- unique(entity)
  held <- lapply(names, entity_tags, entities = entities)
  known <- match(entity, names)
  may <- lapply(tags, function(tag) {
    vapply(held, function(x) anyNA(x) || tag %in% x, NA)[known]
  })
  counts <- which(if (only) may[[1L]] else lengths(held)[known] > 0L)
  first <- counts[!duplicated(owner[counts])]
  cbind(
    data.frame(owner = owner[first], entity = entity[first]),
    lapply(may, function(x) owner[first] %in% owner[x])
  )
}

# The names of the elements at the top of an entity's value, without a prefix.
# NA is among them when some of the value is not known: that of an external or
# undeclared entity.
entity_tags <- function(name, entities) {
  at <- entities$at(name)
  if (is.na(at)) {
    return(NA_character_)
  }
  key <- as.character(at)
  known <- entities$tags[[key]]
  if (is.null(known)) {
    known <- declared_tags(entities$decls[[at]], entities)
    assign(key, known, envir = entities$tags)
  }
  known
}

declared_tags <- function(decl, entities) {
  nodes <- xml2::xml_contents(decl)
  if (length(nodes) == 0L) {
    external <- "^\\s*<!ENTITY\\s+\\S+\\s+(SYSTEM|PUBLIC)\\s"
    unknown <- grepl(external, as.character(decl))
    return(if (unknown) NA_character_ else character())
  }
  type <- xml2::xml_type(nodes)
  refs <- unique(xml2::xml_name(nodes[type == "entity_ref"]))
  unique(c(
    sub("^.*:", "", xml2::xml_name(nodes[type == "element"])),
    unlist(lapply(refs, entity_tags, entities = entities))
  ))
}
