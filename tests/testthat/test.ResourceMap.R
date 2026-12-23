test_that("datapack library loads", {
  expect_true(library(datapack, logical.return=TRUE))
})
test_that("ResourceMap initialization", {
  expect_true(library(datapack, logical.return=TRUE))
  resMap <- new("ResourceMap")

})
test_that("ResourceMap creation from DataPackage triples", {
  library(datapack)
  library(redland)
  library(uuid)
  
  D1ResolveURI <- "https://cn.dataone.org/cn/v2/resolve/"
  dp <- new("DataPackage")
  # Add colons to the id names, so we can check the URL encoding, decoding
  # in the serialzed resource map (URLs encoded, dcterms:identifier not encoded).
  mdId <- sprintf("scimetaId:%s", UUIDgenerate())
  doInId <- sprintf("scidataId:%s", UUIDgenerate())
  doOutId <- sprintf("sciprodId:%s", UUIDgenerate())
  executionId <- sprintf("execution:%s", UUIDgenerate())
 
  # See if the resolve URI is added only once to serialized id
  doId2 <- paste(D1ResolveURI, "id2", sep="")
  doId2 <- sprintf("%s/id2:%s", D1ResolveURI, UUIDgenerate())
 
  user <- "smith"
  data <- charToRaw("1,2,3\n4,5,6")
  format <- "text/csv"
  node <- "urn:node:KNB"
  md1 <- new("DataObject", id=mdId, data, format="eml://ecoinformatics.org/eml-2.1.1", user, node)
  doIn <- new("DataObject", id=doInId, data, format, user, node)
  doOut <- new("DataObject", id=doOutId, data, format, user, node)
  dp <- addMember(dp, md1)
  dp <- addMember(dp, doIn)
  dp <- addMember(dp, doOut)
  
  # Insert metadata document <-> relationships
  dp <- insertRelationship(dp, subjectID=mdId, objectIDs=c(doOutId))
  
  # Insert a typical provenance relationship
  dp <- insertRelationship(dp, subjectID=doOutId, objectIDs=doInId, predicate="http://www.w3.org/ns/prov#wasDerivedFrom")
  dp <- insertRelationship(dp, subjectID=executionId, objectIDs=doInId, predicate="http://www.w3.org/ns/prov#used")
  dp <- insertRelationship(dp, subjectID=doOutId, objectIDs=executionId, predicate="http://www.w3.org/ns/prov#wasGeneratedBy")
  dp <- insertRelationship(dp, subjectID=doId2, objectIDs=doOutId, predicate="http://www.w3.org/ns/prov#wasInformedBy")
  dp <- insertRelationship(dp, subjectID=executionId, objectIDs="2015-01-01T10:02:00", predicate="http://www.w3.org/ns/prov#startedAtTime")
  
  relations <- getRelationships(dp)
  # Test if the data frame with retrieved relationships was constructed correctly
  expect_equal(nrow(relations), 7)
  expect_match(relations[relations$subject == mdId, 'predicate'], "documents")
  
  # Now initialize a ResourceMap with the relationships.
  resMapId <- sprintf("resourceMap:%s", UUIDgenerate())  
  resMap <- new("ResourceMap", id=resMapId)
  expect_equal(class(resMap)[[1]], "ResourceMap")
  resMap <- createFromTriples(resMap, relations, getIdentifiers(dp))
  
  # Serialize the ResourceMap to a file.
  filePath <- sprintf("%s/%s.rdf", tempdir(), resMapId)
  status <- serializeRDF(resMap, filePath)
  found <- grep("wasDerivedFrom", readLines(filePath))
  expect_gt(length(found), 0)
  
  freeResourceMap(resMap)
  rm(resMap)
  
  unlink(filePath)
  
})

test_that("Resource map parsing works", {
  
  # Test methods with a DataPackage that has only one member and no package relationships
  #resMap <- new("ResourceMap", id="urn-uuid-5f3780e4-94a9-4ee6-996e-6b9f0a380f1a")
  #resMap <- parseRDF(resMap, rdf="/Users/slaughter/Downloads/resmap.rdf", asText=FALSE)
  
  resMap <- new("ResourceMap") 
  resMap <- parseRDF(resMap, rdf=system.file("./extdata/resourceMap-sample.xml", package="datapack"),
                     asText=FALSE)
  
  # Package member ids would typically be obtained from the 'documents' relationship from DataONE solr index,
  # but we don't have that available for this test, so they are manually entered here, to assist in the
  # DataONE identifier 'demotion'.
  ids <- c("urn:uuid:c994e155-b730-4707-8825-4fd1347d24f1",
           "urn:uuid:0f33c9d6-57db-46ab-83e9-c1b808d7fdc6",
           "urn:uuid:9fcf1700-e1d7-4c19-b795-6690425e3513",
           "urn:uuid:615206e1-e172-43e7-99ec-3de618690460",
           "urn:uuid:e1f9f28a-c7ee-4e67-acb5-ca9796fd9fd8")
 
  relations <- data.frame(row.names=NULL, stringsAsFactors=F)
  
  parser <- new("Parser", resMap@world)
  # Query the RDF model with a SPARQL query that should return all triples
  queryString <- 'SELECT ?s ?p ?o WHERE { ?s ?p ?o . }'
  queryObj <- new("Query", resMap@world, queryString, base_uri=NULL, query_language="sparql", query_uri=NULL)
  
  relations <- getTriples(resMap, identifiers=ids)
  
  status <- freeResourceMap(resMap)
  
  execId <- relations[relations$object == datapack:::provONEexecution,'subject']
  expect_match(execId, "urn:uuid:c994e155-b730-4707-8825-4fd1347d24f1")
  expect_match(relations[relations$predicate == datapack:::provWasGeneratedBy,'subject'], "urn:uuid:0f33c9d6-57db-46ab-83e9-c1b808d7fdc6")
  expect_match(relations[relations$predicate == datapack:::provUsed,'object'], "urn:uuid:e1f9f28a-c7ee-4e67-acb5-ca9796fd9fd8")
  expect_match(relations[relations$predicate == datapack:::provWasGeneratedBy,'object'], execId)
  expect_match(relations[relations$predicate == datapack:::provUsed,'subject'], execId)
  
  expect_match(relations[relations$predicate == datapack:::provHadPlan,'object'], "urn:uuid:615206e1-e172-43e7-99ec-3de618690460")
  expect_match(relations[relations$predicate == datapack:::provWasDerivedFrom,'subject'], "urn:uuid:0f33c9d6-57db-46ab-83e9-c1b808d7fdc6")
  expect_match(relations[relations$predicate == datapack:::provWasDerivedFrom,'object'], "urn:uuid:e1f9f28a-c7ee-4e67-acb5-ca9796fd9fd8")
  
  
  # Another test of parsing a DataONE resource map
  
  resMap <- new("ResourceMap") 
  resMap <- parseRDF(resMap, rdf=system.file("./extdata/hcdb-resmap.xml", package="datapack"),
                     asText=FALSE)
  
  relations <- data.frame(row.names=NULL, stringsAsFactors=F)
  
  parser <- new("Parser", resMap@world)
  # Query the RDF model with a SPARQL query that should return all triples
  queryString <- 'SELECT ?s ?p ?o WHERE { ?s ?p ?o . }'
  queryObj <- new("Query", resMap@world, queryString, base_uri=NULL, query_language="sparql", query_uri=NULL)
  
  relations <- getTriples(resMap, filter=FALSE)
  
  status <- freeResourceMap(resMap)
  
  #execId <- relations[relations$object == datapack:::provONEexecution,'subject']
  
  expect_match(relations[relations$predicate == datapack:::foafName, 'object'], "DataONE R Client")
      
})

test_that("dcterms:identifier literals never receive resolve URI prefix (#131)", {
  library(datapack)
  library(uuid)

  doId <- sprintf("urn:uuid:%s", UUIDgenerate())
  moId <- sprintf("urn:uuid:%s", UUIDgenerate())
  extId <- sprintf("urn:uuid:%s", UUIDgenerate())
  resolveBase <- "https://cn.dataone.org/cn/v2/resolve"
  doResolveURI <- sprintf("%s/%s", resolveBase, utils::URLencode(doId, reserved=TRUE))

  # Simulate a DataPackage whose relations retain a dcterms:identifier literal
  # from an earlier parsed resource map before addMember() adds doId.
  dp <- new("DataPackage")
  dp <- insertRelationship(
    dp,
    subjectID=doResolveURI,
    objectIDs=doId,
    predicate=datapack:::DCTERMSidentifier,
    subjectType="uri",
    objectTypes="literal",
    dataTypeURIs=datapack:::xsdString
  )
  dp <- insertRelationship(
    dp,
    subjectID=doId,
    objectIDs=doId,
    predicate=datapack:::provAtLocation,
    subjectType="uri",
    objectTypes="literal",
    dataTypeURIs=datapack:::xsdString
  )

  data <- charToRaw("1,2,3\n4,5,6")
  do <- new("DataObject", id=doId, data, format="text/csv")
  mo <- new("DataObject", id=moId, data, format="eml://ecoinformatics.org/eml-2.1.1")
  dp <- addMember(dp, do, mo)

  tf <- tempfile(fileext=".rdf")
  on.exit(unlink(tf), add=TRUE)
  serializePackage(dp, tf)

  parsed <- new("ResourceMap")
  parsed <- parseRDF(parsed, rdf=tf, asText=FALSE)
  triples <- getTriples(parsed, filter=FALSE)
  freeResourceMap(parsed)

  idTriples <- triples[triples$predicate == datapack:::DCTERMSidentifier, ]
  expect_false(any(grepl(resolveBase, idTriples$object, fixed=TRUE)))
  expect_equal(idTriples[idTriples$subject == doResolveURI, "object"], doId)

  locTriples <- triples[triples$predicate == datapack:::provAtLocation, ]
  expect_equal(locTriples$object, doId)

  # Also verify resolve-prefixed identifiers passed directly to createFromTriples
  # produce unencoded bare dcterms:identifier literals, stale resolve-prefixed
  # dcterms:identifier literals in relations are decoded, resolve-prefixed
  # ResourceMap ids avoid double URL-decoding, trailing slashes on resolveURI
  # are handled, and http-URL external identifiers are preserved without wrapping.
  extResolveURI <- sprintf("%s/%s", resolveBase, utils::URLencode(extId, reserved=TRUE))
  httpExtURI <- "https://cn.dataone.org/cn/v1/object/doi:1234/ext1"
  resMapId <- sprintf("%s/foo%%2520bar", resolveBase)
  resMap <- new("ResourceMap", id=resMapId)
  staleRels <- data.frame(
    subject=c(doResolveURI, httpExtURI),
    predicate=c(datapack:::DCTERMSidentifier, datapack:::RDFtype),
    object=c(doResolveURI, datapack:::provONEdata),
    subjectType=c("uri", "uri"),
    objectType=c("literal", "uri"),
    dataTypeURI=c(datapack:::xsdString, NA_character_),
    stringsAsFactors=FALSE
  )
  resMap <- createFromTriples(
    resMap,
    relations=staleRels,
    identifiers=list(doResolveURI),
    resolveURI=paste0(resolveBase, "/"),
    externalIdentifiers=list(extResolveURI, httpExtURI)
  )
  tf2 <- tempfile(fileext=".rdf")
  on.exit(unlink(tf2), add=TRUE)
  serializeRDF(resMap, tf2)
  freeResourceMap(resMap)

  parsed2 <- new("ResourceMap")
  parsed2 <- parseRDF(parsed2, rdf=tf2, asText=FALSE)
  triples2 <- getTriples(parsed2, filter=FALSE)
  freeResourceMap(parsed2)

  idTriples2 <- triples2[triples2$predicate == datapack:::DCTERMSidentifier, ]
  expect_false(any(grepl(resolveBase, idTriples2$object, fixed=TRUE)))
  expect_equal(idTriples2[idTriples2$subject == doResolveURI, "object"], doId)
  expect_equal(idTriples2[idTriples2$subject == extResolveURI, "object"], extId)
  expect_equal(idTriples2[idTriples2$subject == resMapId, "object"], "foo%20bar")
  expect_equal(idTriples2[idTriples2$subject == httpExtURI, "object"], httpExtURI)

  typeTriples2 <- triples2[triples2$predicate == datapack:::RDFtype & triples2$object == datapack:::provONEdata, ]
  expect_equal(typeTriples2$subject, httpExtURI)
})
