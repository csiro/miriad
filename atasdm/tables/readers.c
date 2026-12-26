/*!
 * \file readers.c
 * \brief Routines to read in all ASDM XML tables into a DataSet structure
 * \author Jamie Stevens
 * \version 0.2
 * \copyright GPLv3
 * \date 2023-Feb-23 Initial revision
 */

#include <complex.h>
#include <libxml/parser.h>
#include <libxml/tree.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include "include/dataset.h"
#include "include/errors.h"
#include "include/memory.h"
#include "include/types.h"
#include "include/types/asdm_table_types.h"
#include "io/io.h"
#include "tables/asdm.h"
#include "tables/readers.h"

/* -------------------------------------------------------------------------- */
/* Generic XML / ASDM value parsing helpers                                   */
/* -------------------------------------------------------------------------- */

static int parse_enum_str(const char *s, const char *const *names, int count,
                          int fallback) {
  if (s == NULL) {
    return fallback;
  }
  for (int i = 0; i < count; i++) {
    if ((names[i] != NULL) && (strcmp(s, names[i]) == 0)) {
      return i;
    }
  }
  return fallback;
}

static int parse_tag_id(const char *s) {
  if (s == NULL) {
    return -1;
  }
  const char *us = strrchr(s, '_');
  if (us != NULL) {
    return atoi(us + 1);
  }
  return atoi(s);
}

static bool parse_bool_str(const char *s) {
  if (s == NULL) {
    return false;
  }
  return (strcmp(s, "true") == 0) || (strcmp(s, "1") == 0);
}

static void parse_arraytime_interval(const char *s, ArrayTimeInterval *out) {
  if ((s == NULL) || (out == NULL)) {
    return;
  }
  unsigned long long st = 0;
  long long dur = 0;
  if (sscanf(s, "%llu %lld", &st, &dur) >= 1) {
    out->start = (ArrayTime)st;
    out->duration = (Interval)dur;
  }
}

static char *node_text(xmlNodePtr node) {
  if (node == NULL) {
    return NULL;
  }
  xmlChar *xc = xmlNodeGetContent(node);
  if (xc == NULL) {
    return NULL;
  }
  char *dup = strdup((const char *)xc);
  xmlFree(xc);
  return dup;
}

static xmlNodePtr find_child(xmlNodePtr parent, const char *name) {
  for (xmlNodePtr cur = parent->children; cur != NULL; cur = cur->next) {
    if ((cur->type == XML_ELEMENT_NODE) &&
        (strcmp((const char *)cur->name, name) == 0)) {
      return cur;
    }
  }
  return NULL;
}

static void parse_entity_ref_node(xmlNodePtr wrapper, EntityRef *out) {
  if ((wrapper == NULL) || (out == NULL)) {
    return;
  }
  xmlNodePtr er = find_child(wrapper, "EntityRef");
  if (er == NULL) {
    er = wrapper;
  }
  xmlChar *eid = xmlGetProp(er, BAD_CAST "entityId");
  xmlChar *pid = xmlGetProp(er, BAD_CAST "partId");
  xmlChar *etn = xmlGetProp(er, BAD_CAST "entityTypeName");
  if (eid != NULL) {
    strncpy(out->entity_uid, (const char *)eid, ENTITYREF_ID_STRING_LENGTH - 1);
    xmlFree(eid);
  }
  if (pid != NULL) {
    strncpy(out->part_id, (const char *)pid, ENTITYREF_ID_STRING_LENGTH - 1);
    xmlFree(pid);
  }
  if (etn != NULL) {
    strncpy(out->entity_type, (const char *)etn, TAG_LENGTH - 1);
    xmlFree(etn);
  }
}

/* Tokenize ASDM array string "<ndim> <d0> [<d1>] <tok0> <tok1> ..." */
typedef struct {
  int ndim;
  int dims[4];
  int ntokens;
  char **tokens;
} AsdmArrayTokens;

static void free_array_tokens(AsdmArrayTokens *at) {
  if (at == NULL) {
    return;
  }
  for (int i = 0; i < at->ntokens; i++) {
    free(at->tokens[i]);
  }
  free(at->tokens);
  at->tokens = NULL;
  at->ntokens = 0;
}

static bool parse_array_tokens(const char *s, AsdmArrayTokens *out) {
  memset(out, 0, sizeof(*out));
  if (s == NULL) {
    return false;
  }
  const char *p = s;
  char *endp = NULL;
  out->ndim = (int)strtol(p, &endp, 10);
  if ((endp == p) || (out->ndim <= 0) || (out->ndim > 4)) {
    return false;
  }
  p = endp;
  for (int d = 0; d < out->ndim; d++) {
    out->dims[d] = (int)strtol(p, &endp, 10);
    if (endp == p) {
      return false;
    }
    p = endp;
  }

  int cap = 16;
  out->tokens = (char **)malloc((size_t)cap * sizeof(char *));
  while (*p != '\0') {
    while ((*p == ' ') || (*p == '\t') || (*p == '\n') || (*p == '\r')) {
      p++;
    }
    if (*p == '\0') {
      break;
    }
    const char *start = p;
    size_t len = 0;
    if (*p == '"') {
      start = ++p;
      while ((*p != '\0') && (*p != '"')) {
        p++;
      }
      len = (size_t)(p - start);
      if (*p == '"') {
        p++;
      }
    } else {
      while ((*p != '\0') && (*p != ' ') && (*p != '\t') && (*p != '\n') &&
             (*p != '\r')) {
        p++;
      }
      len = (size_t)(p - start);
    }
    if (out->ntokens >= cap) {
      cap *= 2;
      out->tokens = (char **)realloc(out->tokens, (size_t)cap * sizeof(char *));
    }
    char *tok = (char *)malloc(len + 1);
    memcpy(tok, start, len);
    tok[len] = '\0';
    out->tokens[out->ntokens++] = tok;
  }
  return true;
}

static xmlDocPtr open_table_xml(DataSet *dataset, const char *filename,
                                bool required, asdmlib_err *error,
                                xmlNodePtr *root_out) {
  char table_path[3 * ASDMLIB_DATASET_DIRECTORY_LENGTH];
  table_full_path(table_path, dataset, filename, error);
  if ((error != NULL) && (error->errorcode != ASDMLIB_ERROR_NO_ERROR)) {
    return NULL;
  }
  if (access(table_path, F_OK) != 0) {
    if (required) {
      ASDMLIB_SETERROR(error, ASDMLIB_ERROR_DATASET_TABLE_NOT_FOUND);
    }
    return NULL;
  }
  xmlDocPtr doc = xmlReadFile(table_path, NULL, XML_PARSE_NOBLANKS | XML_PARSE_HUGE);
  if (doc == NULL) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_DATASET_TABLE_NOT_FOUND);
    return NULL;
  }
  *root_out = xmlDocGetRootElement(doc);
  if (*root_out == NULL) {
    xmlFreeDoc(doc);
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_DATASET_TABLE_NOT_FOUND);
    return NULL;
  }
  return doc;
}

#define APPEND_ROW(head_ptr, row_ptr)        \
  do {                                       \
    if (*(head_ptr) == NULL) {               \
      *(head_ptr) = (row_ptr);               \
    } else {                                 \
      typeof(*(head_ptr)) _q = *(head_ptr);  \
      while (_q->next != NULL) {             \
        _q = _q->next;                       \
      }                                      \
      _q->next = (row_ptr);                  \
    }                                        \
  } while (0)

/* -------------------------------------------------------------------------- */
/* Individual table readers                                                   */
/* -------------------------------------------------------------------------- */

void read_asdm_table(DataSet *dataset, asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);
  if (dataset == NULL) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_NULL_DATASET_PROVIDED);
    return;
  }
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(dataset, "ASDM.xml", true, error, &root);
  if (doc == NULL) {
    return;
  }
  /* Parse ContainerEntity or TimeOfCreation if present */
  for (xmlNodePtr cur = root->children; cur != NULL; cur = cur->next) {
    if (cur->type != XML_ELEMENT_NODE) {
      continue;
    }
    if (strcmp((const char *)cur->name, "ContainerEntity") == 0) {
      xmlChar *eid = xmlGetProp(cur, BAD_CAST "entityId");
      if (eid != NULL) {
        const char *slash = strrchr((const char *)eid, '/');
        const char *tail = slash ? (slash + 1) : (const char *)eid;
        strncpy(dataset->entity_uid_base, tail, ASDMLIB_UID_ELEMENT_LENGTH - 1);
        xmlFree(eid);
      }
    }
  }
  xmlFreeDoc(doc);
}

static void read_station_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "Station.xml", false, err, &root);
  if (doc == NULL) return;
  const char *st_strs[] = STATIONTYPE_STRINGS;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    StationTable *r = NULL;
    CALLOC(r, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "stationId") == 0) r->stationId.id = parse_tag_id(txt);
      else if (strcmp(nm, "name") == 0 && txt) strncpy(r->name, txt, TAG_LENGTH - 1);
      else if (strcmp(nm, "type") == 0) r->type = parse_enum_str(txt, st_strs, STATIONTYPE_COUNT, 0);
      else if (strcmp(nm, "position") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at)) {
          for (int i = 0; i < 3 && i < at.ntokens; i++) r->position[i] = strtod(at.tokens[i], NULL);
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    APPEND_ROW(&ds->asdm.station_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_antenna_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "Antenna.xml", true, err, &root);
  if (doc == NULL) return;
  const char *mk_strs[] = ANTENNAMAKE_STRINGS;
  const char *tp_strs[] = ANTENNATYPE_STRINGS;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    AntennaTable *r = NULL;
    CALLOC(r, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "antennaId") == 0) r->antennaId.id = parse_tag_id(txt);
      else if (strcmp(nm, "name") == 0 && txt) strncpy(r->name, txt, TAG_LENGTH - 1);
      else if (strcmp(nm, "antennaMake") == 0) r->antennaMake = parse_enum_str(txt, mk_strs, ANTENNAMAKE_COUNT, 0);
      else if (strcmp(nm, "antennaType") == 0) r->antennaType = parse_enum_str(txt, tp_strs, ANTENNATYPE_COUNT, 0);
      else if (strcmp(nm, "dishDiameter") == 0 && txt) r->dishDiameter = strtod(txt, NULL);
      else if (strcmp(nm, "time") == 0 && txt) r->time = strtoull(txt, NULL, 10);
      else if (strcmp(nm, "stationId") == 0) r->stationId.id = parse_tag_id(txt);
      else if (strcmp(nm, "position") == 0 || strcmp(nm, "offset") == 0) {
        double *dst = (strcmp(nm, "position") == 0) ? r->position : r->offset;
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at)) {
          for (int i = 0; i < 3 && i < at.ntokens; i++) dst[i] = strtod(at.tokens[i], NULL);
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    APPEND_ROW(&ds->asdm.antenna_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_spectralwindow_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "SpectralWindow.xml", true, err, &root);
  if (doc == NULL) return;
  const char *bb_strs[] = BASEBANDNAME_STRINGS;
  const char *ns_strs[] = NETSIDEBAND_STRINGS;
  const char *sp_strs[] = SIDEBANDPROCESSINGMODE_STRINGS;
  const char *wf_strs[] = WINDOWFUNCTION_STRINGS;
  const char *cb_strs[] = CORRELATIONBIT_STRINGS;
  const char *fr_strs[] = FREQUENCYREFERENCECODE_STRINGS;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    SpectralWindowTable *r = NULL;
    CALLOC(r, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "spectralWindowId") == 0) r->spectralWindowId.id = parse_tag_id(txt);
      else if (strcmp(nm, "basebandName") == 0) r->basebandName = parse_enum_str(txt, bb_strs, BASEBANDNAME_COUNT, 0);
      else if (strcmp(nm, "netSideband") == 0) r->netSideband = parse_enum_str(txt, ns_strs, NETSIDEBAND_COUNT, 0);
      else if (strcmp(nm, "numChan") == 0 && txt) r->numChan = strtoul(txt, NULL, 10);
      else if (strcmp(nm, "refFreq") == 0 && txt) r->refFreq = strtod(txt, NULL);
      else if (strcmp(nm, "sidebandProcessingMode") == 0) r->sidebandProcessingMode = parse_enum_str(txt, sp_strs, SIDEBANDPROCESSINGMODE_COUNT, 0);
      else if (strcmp(nm, "totBandwidth") == 0 && txt) r->totBandwidth = strtod(txt, NULL);
      else if (strcmp(nm, "windowFunction") == 0) r->windowFunction = parse_enum_str(txt, wf_strs, WINDOWFUNCTION_COUNT, 0);
      else if (strcmp(nm, "numBin") == 0 && txt) r->numBin = atoi(txt);
      else if (strcmp(nm, "chanFreqStart") == 0 && txt) r->chanFreqStart = strtod(txt, NULL);
      else if (strcmp(nm, "chanFreqStep") == 0 && txt) r->chanFreqStep = strtod(txt, NULL);
      else if (strcmp(nm, "chanWidth") == 0 && txt) r->chanWidth = strtod(txt, NULL);
      else if (strcmp(nm, "effectiveBw") == 0 && txt) r->effectiveBw = strtod(txt, NULL);
      else if (strcmp(nm, "correlationBit") == 0) r->correlationBit = parse_enum_str(txt, cb_strs, CORRELATIONBIT_COUNT, 0);
      else if (strcmp(nm, "measFreqRef") == 0) r->measFreqRef = parse_enum_str(txt, fr_strs, FREQUENCYREFERENCECODE_COUNT, 0);
      else if (strcmp(nm, "name") == 0 && txt) strncpy(r->name, txt, TAG_LENGTH - 1);
      else if (strcmp(nm, "oversampling") == 0) r->oversampling = parse_bool_str(txt);
      else if (strcmp(nm, "quantization") == 0) r->quantization = parse_bool_str(txt);
      else if (strcmp(nm, "refChan") == 0 && txt) r->refChan = strtod(txt, NULL);
      else if (strcmp(nm, "resolution") == 0 && txt) r->resolution = strtod(txt, NULL);
      else if (strcmp(nm, "numAssocValues") == 0 && txt) r->numAssocValues = atoi(txt);
      else if (strcmp(nm, "chanFreqArray") == 0 || strcmp(nm, "chanWidthArray") == 0 ||
               strcmp(nm, "effectiveBwArray") == 0 || strcmp(nm, "resolutionArray") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          double *arr = NULL;
          CALLOC(arr, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) arr[i] = strtod(at.tokens[i], NULL);
          if (strcmp(nm, "chanFreqArray") == 0) r->chanFreqArray = arr;
          else if (strcmp(nm, "chanWidthArray") == 0) r->chanWidthArray = arr;
          else if (strcmp(nm, "effectiveBwArray") == 0) r->effectiveBwArray = arr;
          else r->resolutionArray = arr;
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    APPEND_ROW(&ds->asdm.spectralwindow_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_polarization_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "Polarization.xml", true, err, &root);
  if (doc == NULL) return;
  const char *st_strs[] = STOKESPARAMETER_STRINGS;
  const char *pt_strs[] = POLARIZATIONTYPE_STRINGS;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    PolarizationTable *r = NULL;
    CALLOC(r, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "polarizationId") == 0) r->polarizationId.id = parse_tag_id(txt);
      else if (strcmp(nm, "numCorr") == 0 && txt) r->numCorr = atoi(txt);
      else if (strcmp(nm, "corrType") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          CALLOC(r->corrType, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) {
            r->corrType[i] = parse_enum_str(at.tokens[i], st_strs, STOKESPARAMETER_COUNT, 0);
          }
          free_array_tokens(&at);
        }
      } else if (strcmp(nm, "corrProduct") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ndim == 2 && at.dims[0] > 0) {
          CALLOC(r->corrProduct, at.dims[0]);
          for (int i = 0; i < at.dims[0]; i++) {
            CALLOC(r->corrProduct[i], 2);
            for (int j = 0; j < 2 && (i * 2 + j) < at.ntokens; j++) {
              r->corrProduct[i][j] = parse_enum_str(at.tokens[i * 2 + j], pt_strs, POLARIZATIONTYPE_COUNT, 0);
            }
          }
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    APPEND_ROW(&ds->asdm.polarization_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_datadescription_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "DataDescription.xml", true, err, &root);
  if (doc == NULL) return;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    DataDescriptionTable *r = NULL;
    CALLOC(r, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "dataDescriptionId") == 0) r->dataDescriptionId.id = parse_tag_id(txt);
      else if (strcmp(nm, "spectralWindowId") == 0) r->spectralWindowId.id = parse_tag_id(txt);
      else if (strcmp(nm, "polOrHoloId") == 0 && txt) {
        if (strncmp(txt, "Holography", 10) == 0) {
          r->dataDescriptionType = DATADESCRIPTION_TYPE_HOLOGRAPHY;
          r->holographyId.id = parse_tag_id(txt);
        } else {
          r->dataDescriptionType = DATADESCRIPTION_TYPE_POLARIZATION;
          r->polarizationId.id = parse_tag_id(txt);
        }
      }
      free(txt);
    }
    APPEND_ROW(&ds->asdm.datadescription_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_configdescription_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "ConfigDescription.xml", true, err, &root);
  if (doc == NULL) return;
  const char *cm_strs[] = CORRELATIONMODE_STRINGS;
  const char *apc_strs[] = ATMPHASECORRECTION_STRINGS;
  const char *pt_strs[] = PROCESSORTYPE_STRINGS;
  const char *sr_strs[] = SPECTRALRESOLUTIONTYPE_STRINGS;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    ConfigDescriptionTable *r = NULL;
    CALLOC(r, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "configDescriptionId") == 0) r->configDescriptionId.id = parse_tag_id(txt);
      else if (strcmp(nm, "numAntenna") == 0 && txt) r->numAntenna = atoi(txt);
      else if (strcmp(nm, "numDataDescription") == 0 && txt) r->numDataDescription = atoi(txt);
      else if (strcmp(nm, "numFeed") == 0 && txt) r->numFeed = atoi(txt);
      else if (strcmp(nm, "correlationMode") == 0) r->correlationMode = parse_enum_str(txt, cm_strs, CORRELATIONMODE_COUNT, 0);
      else if (strcmp(nm, "numAtmPhaseCorrection") == 0 && txt) r->numAtmPhaseCorrection = atoi(txt);
      else if (strcmp(nm, "processorType") == 0) r->processorType = parse_enum_str(txt, pt_strs, PROCESSORTYPE_COUNT, 0);
      else if (strcmp(nm, "spectralType") == 0) r->spectralType = parse_enum_str(txt, sr_strs, SPECTRALRESOLUTIONTYPE_COUNT, 0);
      else if (strcmp(nm, "processorId") == 0) r->processorId.id = parse_tag_id(txt);
      else if (strcmp(nm, "atmPhaseCorrection") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          CALLOC(r->atmPhaseCorrection, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) {
            r->atmPhaseCorrection[i] = parse_enum_str(at.tokens[i], apc_strs, ATMPHASECORRECTION_COUNT, 0);
          }
          free_array_tokens(&at);
        }
      } else if (strcmp(nm, "antennaId") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          CALLOC(r->antennaId, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) r->antennaId[i].id = parse_tag_id(at.tokens[i]);
          free_array_tokens(&at);
        }
      } else if (strcmp(nm, "feedId") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          CALLOC(r->feedId, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) r->feedId[i] = atoi(at.tokens[i]);
          free_array_tokens(&at);
        }
      } else if (strcmp(nm, "switchCycleId") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          CALLOC(r->switchCycleId, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) r->switchCycleId[i].id = parse_tag_id(at.tokens[i]);
          free_array_tokens(&at);
        }
      } else if (strcmp(nm, "dataDescriptionId") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          r->numDataDescription = at.ntokens;
          CALLOC(r->dataDescriptionId, at.ntokens);
          CALLOC(r->dataDescriptionType, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) {
            r->dataDescriptionId[i].id = parse_tag_id(at.tokens[i]);
            r->dataDescriptionType[i] = DATADESCRIPTION_TYPE_POLARIZATION;
          }
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    APPEND_ROW(&ds->asdm.configdescription_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_field_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "Field.xml", true, err, &root);
  if (doc == NULL) return;
  const char *dc_strs[] = DIRECTIONREFERENCECODE_STRINGS;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    FieldTable *r = NULL;
    CALLOC(r, 1);
    r->sourceId = -1;
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "fieldId") == 0) r->fieldId.id = parse_tag_id(txt);
      else if (strcmp(nm, "fieldName") == 0 && txt) strncpy(r->fieldName, txt, TAG_LENGTH - 1);
      else if (strcmp(nm, "numPoly") == 0 && txt) r->numPoly = atoi(txt);
      else if (strcmp(nm, "time") == 0 && txt) r->time = strtoull(txt, NULL, 10);
      else if (strcmp(nm, "code") == 0 && txt) strncpy(r->code, txt, TAG_LENGTH - 1);
      else if (strcmp(nm, "directionCode") == 0) r->directionCode = parse_enum_str(txt, dc_strs, DIRECTIONREFERENCECODE_COUNT, 0);
      else if (strcmp(nm, "directionEquinox") == 0 && txt) r->directionEquinox = strtoull(txt, NULL, 10);
      else if (strcmp(nm, "sourceId") == 0 && txt) r->sourceId = atoi(txt);
      else if (strcmp(nm, "delayDir") == 0 || strcmp(nm, "phaseDir") == 0 || strcmp(nm, "referenceDir") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ndim == 2 && at.dims[0] > 0) {
          double **arr = NULL;
          CALLOC(arr, at.dims[0]);
          for (int i = 0; i < at.dims[0]; i++) {
            CALLOC(arr[i], 2);
            for (int j = 0; j < 2 && (i * 2 + j) < at.ntokens; j++) {
              arr[i][j] = strtod(at.tokens[i * 2 + j], NULL);
            }
          }
          if (strcmp(nm, "delayDir") == 0) r->delayDir = arr;
          else if (strcmp(nm, "phaseDir") == 0) r->phaseDir = arr;
          else r->referenceDir = arr;
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    APPEND_ROW(&ds->asdm.field_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_source_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "Source.xml", false, err, &root);
  if (doc == NULL) return;
  const char *dc_strs[] = DIRECTIONREFERENCECODE_STRINGS;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    SourceTable *r = NULL;
    CALLOC(r, 1);
    r->numSpectralWindows = 1;
    CALLOC(r->spectralWindowId, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "sourceId") == 0 && txt) r->sourceId = atoi(txt);
      else if (strcmp(nm, "spectralWindowId") == 0) r->spectralWindowId[0].id = parse_tag_id(txt);
      else if (strcmp(nm, "timeInterval") == 0) parse_arraytime_interval(txt, &r->timeInterval);
      else if (strcmp(nm, "code") == 0 && txt) strncpy(r->code, txt, TAG_LENGTH - 1);
      else if (strcmp(nm, "sourceName") == 0 && txt) strncpy(r->sourceName, txt, TAG_LENGTH - 1);
      else if (strcmp(nm, "directionCode") == 0) r->directionCode = parse_enum_str(txt, dc_strs, DIRECTIONREFERENCECODE_COUNT, 0);
      else if (strcmp(nm, "directionEquinox") == 0 && txt) r->directionEquinox = strtoull(txt, NULL, 10);
      else if (strcmp(nm, "direction") == 0 || strcmp(nm, "properMotion") == 0) {
        double *dst = (strcmp(nm, "direction") == 0) ? r->direction : r->properMotion;
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at)) {
          for (int i = 0; i < 2 && i < at.ntokens; i++) dst[i] = strtod(at.tokens[i], NULL);
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    APPEND_ROW(&ds->asdm.source_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_execblock_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "ExecBlock.xml", false, err, &root);
  if (doc == NULL) return;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    ExecBlockTable *r = NULL;
    CALLOC(r, 1);
    r->used = true;
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "execBlockId") == 0) {
        r->execBlockId.id = parse_tag_id(txt);
        r->used_execBlockId.id = r->execBlockId.id;
      }
      else if (strcmp(nm, "startTime") == 0 && txt) r->startTime = strtoull(txt, NULL, 10);
      else if (strcmp(nm, "endTime") == 0 && txt) r->endTime = strtoull(txt, NULL, 10);
      else if (strcmp(nm, "execBlockNum") == 0 && txt) r->execBlockNum = atoi(txt);
      else if (strcmp(nm, "execBlockUID") == 0) parse_entity_ref_node(c, &r->execBlockUID);
      else if (strcmp(nm, "projectUID") == 0) parse_entity_ref_node(c, &r->projectUID);
      else if (strcmp(nm, "sessionReference") == 0) parse_entity_ref_node(c, &r->sessionReference);
      else if (strcmp(nm, "configName") == 0 && txt) strncpy(r->configName, txt, TAG_LENGTH - 1);
      else if (strcmp(nm, "telescopeName") == 0 && txt) strncpy(r->telescopeName, txt, TAG_LENGTH - 1);
      else if (strcmp(nm, "observerName") == 0 && txt) strncpy(r->observerName, txt, TAG_LENGTH - 1);
      else if (strcmp(nm, "numAntenna") == 0 && txt) r->numAntenna = atoi(txt);
      else if (strcmp(nm, "aborted") == 0) r->aborted = parse_bool_str(txt);
      else if (strcmp(nm, "sBSummaryId") == 0) r->sBSummaryId.id = parse_tag_id(txt);
      else if (strcmp(nm, "antennaId") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          CALLOC(r->antennaId, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) r->antennaId[i].id = parse_tag_id(at.tokens[i]);
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    if (strlen(ds->telescope_name) == 0 && strlen(r->telescopeName) > 0) {
      strncpy(ds->telescope_name, r->telescopeName, ASDMLIB_DATASET_STRING_LENGTH - 1);
    }
    APPEND_ROW(&ds->asdm.execblock_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_scan_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "Scan.xml", false, err, &root);
  if (doc == NULL) return;
  const char *si_strs[] = SCANINTENT_STRINGS;
  const char *cd_strs[] = CALDATAORIGIN_STRINGS;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    ScanTable *r = NULL;
    CALLOC(r, 1);
    r->used = true;
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "scanNumber") == 0 && txt) r->scanNumber = atoi(txt);
      else if (strcmp(nm, "execBlockId") == 0) r->execBlockId.id = parse_tag_id(txt);
      else if (strcmp(nm, "startTime") == 0 && txt) r->startTime = strtoull(txt, NULL, 10);
      else if (strcmp(nm, "endTime") == 0 && txt) r->endTime = strtoull(txt, NULL, 10);
      else if (strcmp(nm, "numIntent") == 0 && txt) r->numIntent = atoi(txt);
      else if (strcmp(nm, "numSubscan") == 0 && txt) r->numSubscan = atoi(txt);
      else if (strcmp(nm, "sourceName") == 0 && txt) strncpy(r->sourceName, txt, TAG_LENGTH - 1);
      else if (strcmp(nm, "scanIntent") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          CALLOC(r->scanIntent, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) r->scanIntent[i] = parse_enum_str(at.tokens[i], si_strs, SCANINTENT_COUNT, 0);
          free_array_tokens(&at);
        }
      } else if (strcmp(nm, "calDataType") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          CALLOC(r->calDataType, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) r->calDataType[i] = parse_enum_str(at.tokens[i], cd_strs, CALDATAORIGIN_COUNT, 0);
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    APPEND_ROW(&ds->asdm.scan_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_subscan_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "Subscan.xml", false, err, &root);
  if (doc == NULL) return;
  const char *ssi_strs[] = SUBSCANINTENT_STRINGS;
  const char *sm_strs[] = SWITCHINGMODE_STRINGS;
  const char *cc_strs[] = CORRELATORCALIBRATION_STRINGS;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    SubscanTable *r = NULL;
    CALLOC(r, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "execBlockId") == 0) r->execBlockId.id = parse_tag_id(txt);
      else if (strcmp(nm, "scanNumber") == 0 && txt) r->scanNumber = atoi(txt);
      else if (strcmp(nm, "subscanNumber") == 0 && txt) r->subscanNumber = atoi(txt);
      else if (strcmp(nm, "startTime") == 0 && txt) r->startTime = strtoull(txt, NULL, 10);
      else if (strcmp(nm, "endTime") == 0 && txt) r->endTime = strtoull(txt, NULL, 10);
      else if (strcmp(nm, "fieldName") == 0 && txt) strncpy(r->fieldName, txt, TAG_LENGTH - 1);
      else if (strcmp(nm, "subscanIntent") == 0) r->subscanIntent = parse_enum_str(txt, ssi_strs, SUBSCANINTENT_COUNT, 0);
      else if (strcmp(nm, "numIntegration") == 0 && txt) r->numIntegration = atoi(txt);
      else if (strcmp(nm, "subscanMode") == 0) r->subscanMode = parse_enum_str(txt, sm_strs, SWITCHINGMODE_COUNT, 0);
      else if (strcmp(nm, "correlatorCalibration") == 0) r->correlatorCalibration = parse_enum_str(txt, cc_strs, CORRELATORCALIBRATION_COUNT, 0);
      free(txt);
    }
    APPEND_ROW(&ds->asdm.subscan_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_main_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "Main.xml", true, err, &root);
  if (doc == NULL) return;
  const char *ts_strs[] = TIMESAMPLING_STRINGS;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    MainTable *r = NULL;
    CALLOC(r, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "time") == 0 && txt) r->time = strtoull(txt, NULL, 10);
      else if (strcmp(nm, "numAntenna") == 0 && txt) r->numAntenna = atoi(txt);
      else if (strcmp(nm, "timeSampling") == 0) r->timeSampling = parse_enum_str(txt, ts_strs, TIMESAMPLING_COUNT, 0);
      else if (strcmp(nm, "interval") == 0 && txt) r->interval = strtoll(txt, NULL, 10);
      else if (strcmp(nm, "numIntegration") == 0 && txt) r->numIntegration = atoi(txt);
      else if (strcmp(nm, "scanNumber") == 0 && txt) r->scanNumber = atoi(txt);
      else if (strcmp(nm, "subscanNumber") == 0 && txt) r->subscanNumber = atoi(txt);
      else if (strcmp(nm, "dataSize") == 0 && txt) r->dataSize = strtoll(txt, NULL, 10);
      else if (strcmp(nm, "dataUID") == 0) parse_entity_ref_node(c, &r->dataUID);
      else if (strcmp(nm, "configDescriptionId") == 0) r->configDescriptionId.id = parse_tag_id(txt);
      else if (strcmp(nm, "execBlockId") == 0) r->execBlockId.id = parse_tag_id(txt);
      else if (strcmp(nm, "fieldId") == 0) r->fieldId.id = parse_tag_id(txt);
      else if (strcmp(nm, "stateId") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          CALLOC(r->stateId, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) r->stateId[i].id = parse_tag_id(at.tokens[i]);
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    APPEND_ROW(&ds->asdm.main_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_syscal_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "SysCal.xml", false, err, &root);
  if (doc == NULL) return;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    SysCal *r = NULL;
    CALLOC(r, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "antennaId") == 0) r->antennaId.id = parse_tag_id(txt);
      else if (strcmp(nm, "spectralWindowId") == 0) r->spectralWindowId.id = parse_tag_id(txt);
      else if (strcmp(nm, "timeInterval") == 0) parse_arraytime_interval(txt, &r->timeInterval);
      else if (strcmp(nm, "feedId") == 0 && txt) r->feedId = atoi(txt);
      else if (strcmp(nm, "numReceptor") == 0 && txt) r->numReceptor = atoi(txt);
      else if (strcmp(nm, "numChan") == 0 && txt) r->numChan = atoi(txt);
      else if (strcmp(nm, "tsysFlag") == 0) r->tsysFlag = parse_bool_str(txt);
      else if (strcmp(nm, "tantFlag") == 0) r->tantFlag = parse_bool_str(txt);
      else if (strcmp(nm, "tcalFlag") == 0) r->tcalFlag = parse_bool_str(txt);
      else if (strcmp(nm, "trxFlag") == 0) r->trxFlag = parse_bool_str(txt);
      else if (strcmp(nm, "tskyFlag") == 0) r->tskyFlag = parse_bool_str(txt);
      else if (strcmp(nm, "tantTsysFlag") == 0) r->tantTsysFlag = parse_bool_str(txt);
      else if (strcmp(nm, "phaseDiffFlag") == 0) r->phaseDiffFlag = parse_bool_str(txt);
      else if (strcmp(nm, "tsysSpectrum") == 0 || strcmp(nm, "tantSpectrum") == 0 ||
               strcmp(nm, "tcalSpectrum") == 0 || strcmp(nm, "trxSpectrum") == 0 ||
               strcmp(nm, "tskySpectrum") == 0 || strcmp(nm, "tantTsysSpectrum") == 0 ||
               strcmp(nm, "phaseDiffSpectrum") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ndim == 2 && at.dims[0] > 0 && at.dims[1] > 0) {
          double **arr = NULL;
          CALLOC(arr, at.dims[0]);
          for (int i = 0; i < at.dims[0]; i++) {
            CALLOC(arr[i], at.dims[1]);
            for (int j = 0; j < at.dims[1] && (i * at.dims[1] + j) < at.ntokens; j++) {
              arr[i][j] = strtod(at.tokens[i * at.dims[1] + j], NULL);
            }
          }
          if (strcmp(nm, "tsysSpectrum") == 0) {
            r->tsysSpectrum = arr;
            r->numReceptor = at.dims[0];
            r->numChan = at.dims[1];
          }
          else if (strcmp(nm, "tantSpectrum") == 0) r->tantSpectrum = arr;
          else if (strcmp(nm, "tcalSpectrum") == 0) r->tcalSpectrum = arr;
          else if (strcmp(nm, "trxSpectrum") == 0) r->trxSpectrum = arr;
          else if (strcmp(nm, "tskySpectrum") == 0) r->tskySpectrum = arr;
          else if (strcmp(nm, "tantTsysSpectrum") == 0) r->tantTsysSpectrum = arr;
          else r->phaseDiffSpectrum = arr;
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    APPEND_ROW(&ds->asdm.syscal_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_syspower_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "SysPower.xml", false, err, &root);
  if (doc == NULL) return;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    SysPower *r = NULL;
    CALLOC(r, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "antennaId") == 0) r->antennaId.id = parse_tag_id(txt);
      else if (strcmp(nm, "spectralWindowId") == 0) r->spectralWindowId.id = parse_tag_id(txt);
      else if (strcmp(nm, "feedId") == 0 && txt) r->feedId = atoi(txt);
      else if (strcmp(nm, "timeInterval") == 0) parse_arraytime_interval(txt, &r->timeInterval);
      else if (strcmp(nm, "numReceptor") == 0 && txt) r->numReceptor = atoi(txt);
      else if (strcmp(nm, "switchedPowerDifference") == 0 ||
               strcmp(nm, "switchedPowerSum") == 0 ||
               strcmp(nm, "requantizerGain") == 0) {
        double *dst = (strcmp(nm, "switchedPowerDifference") == 0)
                          ? r->switchedPowerDifference
                          : (strcmp(nm, "switchedPowerSum") == 0 ? r->switchedPowerSum
                                                                 : r->requantizerGain);
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at)) {
          for (int i = 0; i < SYSPOWER_MAX_NUM_RECEPTORS && i < at.ntokens; i++) {
            dst[i] = strtod(at.tokens[i], NULL);
          }
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    APPEND_ROW(&ds->asdm.syspower_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_weather_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "Weather.xml", false, err, &root);
  if (doc == NULL) return;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    WeatherTable *r = NULL;
    CALLOC(r, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "stationId") == 0) r->stationId.id = parse_tag_id(txt);
      else if (strcmp(nm, "timeInterval") == 0) parse_arraytime_interval(txt, &r->timeInterval);
      else if (strcmp(nm, "pressure") == 0 && txt) r->pressure = strtod(txt, NULL);
      else if (strcmp(nm, "relHumidity") == 0 && txt) r->relHumidity = strtod(txt, NULL);
      else if (strcmp(nm, "temperature") == 0 && txt) r->temperature = strtod(txt, NULL);
      else if (strcmp(nm, "dewPoint") == 0 && txt) r->dewPoint = strtod(txt, NULL);
      else if (strcmp(nm, "windDirection") == 0 && txt) r->windDirection = strtod(txt, NULL);
      else if (strcmp(nm, "windSpeed") == 0 && txt) r->windSpeed = strtod(txt, NULL);
      else if (strcmp(nm, "windMax") == 0 && txt) r->windMax = strtod(txt, NULL);
      free(txt);
    }
    APPEND_ROW(&ds->asdm.weather_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_state_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "State.xml", false, err, &root);
  if (doc == NULL) return;
  const char *cd_strs[] = CALIBRATIONDEVICE_STRINGS;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    StateTable *r = NULL;
    CALLOC(r, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "stateId") == 0) r->stateId.id = parse_tag_id(txt);
      else if (strcmp(nm, "calDeviceName") == 0) r->calDeviceName = parse_enum_str(txt, cd_strs, CALIBRATIONDEVICE_COUNT, 0);
      else if (strcmp(nm, "sig") == 0) r->sig = parse_bool_str(txt);
      else if (strcmp(nm, "ref") == 0) r->ref = parse_bool_str(txt);
      else if (strcmp(nm, "onSky") == 0) r->onSky = parse_bool_str(txt);
      else if (strcmp(nm, "weight") == 0 && txt) r->weight = strtod(txt, NULL);
      free(txt);
    }
    APPEND_ROW(&ds->asdm.state_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_feed_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "Feed.xml", false, err, &root);
  if (doc == NULL) return;
  const char *pt_strs[] = POLARIZATIONTYPE_STRINGS;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    FeedTable *r = NULL;
    CALLOC(r, 1);
    r->numAntennas = 1;
    CALLOC(r->antennaId, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "feedId") == 0 && txt) r->feedId = atoi(txt);
      else if (strcmp(nm, "numReceptor") == 0 && txt) r->numReceptor = atoi(txt);
      else if (strcmp(nm, "antennaId") == 0) r->antennaId[0].id = parse_tag_id(txt);
      else if (strcmp(nm, "receiverId") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          CALLOC(r->receiverId, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) r->receiverId[i] = atoi(at.tokens[i]);
          free_array_tokens(&at);
        }
      } else if (strcmp(nm, "polarizationTypes") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          CALLOC(r->polarizationTypes, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) {
            r->polarizationTypes[i] = parse_enum_str(at.tokens[i], pt_strs, POLARIZATIONTYPE_COUNT, 0);
          }
          free_array_tokens(&at);
        }
      } else if (strcmp(nm, "receptorAngle") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          CALLOC(r->receptorAngle, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) r->receptorAngle[i] = strtod(at.tokens[i], NULL);
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    if ((r->numAntennas > 0) && (r->numReceptor > 0)) {
      CALLOC(r->beamOffset, r->numAntennas);
      CALLOC(r->focusReference, r->numAntennas);
      CALLOC(r->polResponse, r->numAntennas);
      for (int i = 0; i < r->numAntennas; i++) {
        CALLOC(r->beamOffset[i], r->numReceptor);
        CALLOC(r->focusReference[i], r->numReceptor);
        CALLOC(r->polResponse[i], r->numReceptor);
        for (int j = 0; j < r->numReceptor; j++) {
          CALLOC(r->beamOffset[i][j], 2);
          CALLOC(r->focusReference[i][j], 3);
          CALLOC(r->polResponse[i][j], r->numReceptor);
        }
      }
    }
    APPEND_ROW(&ds->asdm.feed_table_head, r);
  }
  xmlFreeDoc(doc);
}

static void read_flag_table(DataSet *ds, asdmlib_err *err) {
  xmlNodePtr root = NULL;
  xmlDocPtr doc = open_table_xml(ds, "Flag.xml", false, err, &root);
  if (doc == NULL) return;
  const char *pt_strs[] = POLARIZATIONTYPE_STRINGS;
  for (xmlNodePtr row = root->children; row != NULL; row = row->next) {
    if ((row->type != XML_ELEMENT_NODE) || strcmp((const char *)row->name, "row") != 0) continue;
    FlagTable *r = NULL;
    CALLOC(r, 1);
    for (xmlNodePtr c = row->children; c != NULL; c = c->next) {
      if (c->type != XML_ELEMENT_NODE) continue;
      char *txt = node_text(c);
      const char *nm = (const char *)c->name;
      if (strcmp(nm, "flagId") == 0) r->flagId.id = parse_tag_id(txt);
      else if (strcmp(nm, "startTime") == 0 && txt) r->startTime = strtoull(txt, NULL, 10);
      else if (strcmp(nm, "endTime") == 0 && txt) r->endTime = strtoull(txt, NULL, 10);
      else if (strcmp(nm, "reason") == 0 && txt) strncpy(r->reason, txt, ASDMLIB_FLAGREASON_LENGTH - 1);
      else if (strcmp(nm, "numAntenna") == 0 && txt) r->numAntenna = atoi(txt);
      else if (strcmp(nm, "antennaId") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          r->numAntenna = at.ntokens;
          CALLOC(r->antennaId, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) r->antennaId[i].id = parse_tag_id(at.tokens[i]);
          free_array_tokens(&at);
        }
      } else if (strcmp(nm, "numPolarizationType") == 0 && txt) {
        r->numPolarizationType = atoi(txt);
      } else if (strcmp(nm, "polarizationType") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          r->numPolarizationType = at.ntokens;
          CALLOC(r->polarizationType, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) {
            r->polarizationType[i] = parse_enum_str(at.tokens[i], pt_strs, POLARIZATIONTYPE_COUNT, 0);
          }
          free_array_tokens(&at);
        }
      } else if (strcmp(nm, "numSpectralWindow") == 0 && txt) {
        r->numSpectralWindow = atoi(txt);
      } else if (strcmp(nm, "spectralWindowId") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          r->numSpectralWindow = at.ntokens;
          CALLOC(r->spectralWindowId, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) r->spectralWindowId[i].id = parse_tag_id(at.tokens[i]);
          free_array_tokens(&at);
        }
      } else if (strcmp(nm, "numPairedAntenna") == 0 && txt) {
        r->numPairedAntenna = atoi(txt);
      } else if (strcmp(nm, "pairedAntennaId") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ntokens > 0) {
          r->numPairedAntenna = at.ntokens;
          CALLOC(r->pairedAntennaId, at.ntokens);
          for (int i = 0; i < at.ntokens; i++) r->pairedAntennaId[i].id = parse_tag_id(at.tokens[i]);
          free_array_tokens(&at);
        }
      } else if (strcmp(nm, "numChan") == 0 && txt) {
        r->numChan = atoi(txt);
      } else if (strcmp(nm, "channel") == 0) {
        AsdmArrayTokens at;
        if (parse_array_tokens(txt, &at) && at.ndim == 2 && at.dims[0] > 0 && at.dims[1] >= 3) {
          r->numChan = at.dims[0];
          CALLOC(r->channel, at.dims[0]);
          for (int i = 0; i < at.dims[0]; i++) {
            CALLOC(r->channel[i], 3);
            for (int j = 0; j < 3 && (i * at.dims[1] + j) < at.ntokens; j++) {
              r->channel[i][j] = atoi(at.tokens[i * at.dims[1] + j]);
            }
          }
          free_array_tokens(&at);
        }
      }
      free(txt);
    }
    APPEND_ROW(&ds->asdm.flag_table_head, r);
  }
  xmlFreeDoc(doc);
}

/*!
 * \brief Read all the XML tables in a dataset into the structure
 */
void read_dataset(DataSet *dataset, asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);

  if (dataset == NULL) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_NULL_DATASET_PROVIDED);
    return;
  }

  char dataset_dir[3 * ASDMLIB_DATASET_DIRECTORY_LENGTH];
  dataset_full_path(dataset_dir, dataset, error);
  if (!checkdir(dataset_dir, NULL)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_DATASET_DIRECTORY_NOT_FOUND);
    return;
  }

  read_asdm_table(dataset, error);
  if ((error != NULL) && (error->errorcode != ASDMLIB_ERROR_NO_ERROR)) {
    return;
  }

  read_station_table(dataset, error);
  read_antenna_table(dataset, error);
  read_spectralwindow_table(dataset, error);
  read_polarization_table(dataset, error);
  read_datadescription_table(dataset, error);
  read_configdescription_table(dataset, error);
  read_field_table(dataset, error);
  read_source_table(dataset, error);
  read_execblock_table(dataset, error);
  read_scan_table(dataset, error);
  read_subscan_table(dataset, error);
  read_state_table(dataset, error);
  read_feed_table(dataset, error);
  read_main_table(dataset, error);
  read_syscal_table(dataset, error);
  read_syspower_table(dataset, error);
  read_weather_table(dataset, error);
  read_flag_table(dataset, error);
}
