/*!
 * \file bdf_reader.c
 * \brief Streaming MIME + XML + binary reader for ASDMBinary (BDF) files
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2026-Dec-10 Initial revision
 */

#include <ctype.h>
#include <libxml/parser.h>
#include <libxml/tree.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "include/dataset.h"
#include "include/errors.h"
#include "include/memory.h"
#include "include/types.h"
#include "io/io.h"
#include "tables/readers.h"

/* -------------------------------------------------------------------------- */
/* Small MIME & XML helpers                                                   */
/* -------------------------------------------------------------------------- */

static void trim_crlf(char *s) {
  size_t n = strlen(s);
  while ((n > 0) && ((s[n - 1] == '\n') || (s[n - 1] == '\r'))) {
    s[--n] = '\0';
  }
}

static bool extract_boundary(const char *hdr_val, char *out, size_t out_len) {
  const char *b = strstr(hdr_val, "boundary=");
  if (b == NULL) {
    return false;
  }
  b += 9;
  if (*b == '"') {
    b++;
    const char *e = strchr(b, '"');
    if (e == NULL) return false;
    size_t n = (size_t)(e - b);
    if (n >= out_len) n = out_len - 1;
    memcpy(out, b, n);
    out[n] = '\0';
    return true;
  }
  size_t i = 0;
  while ((b[i] != '\0') && (b[i] != ';') && !isspace((unsigned char)b[i]) &&
         (i + 1 < out_len)) {
    out[i] = b[i];
    i++;
  }
  out[i] = '\0';
  return i > 0;
}

static int parse_axes_list(const char *axes_str, AxisName *out, int max_axes) {
  if (axes_str == NULL) return 0;
  const char *blob_strs[] = AXISNAME_STRINGS_BLOB;
  char buf[256];
  strncpy(buf, axes_str, sizeof(buf) - 1);
  buf[sizeof(buf) - 1] = '\0';

  int count = 0;
  char *save = NULL;
  for (char *tok = strtok_r(buf, " \t", &save);
       (tok != NULL) && (count < max_axes);
       tok = strtok_r(NULL, " \t", &save)) {
    for (int i = 0; i < AXISNAME_COUNT; i++) {
      if ((blob_strs[i] != NULL) && (strcmp(tok, blob_strs[i]) == 0)) {
        out[count++] = (AxisName)i;
        break;
      }
    }
  }
  return count;
}

static int parse_stokes_list(const char *s, StokesParameter *out, int max_pols) {
  if (s == NULL) return 0;
  const char *st_strs[] = STOKESPARAMETER_STRINGS;
  char buf[256];
  strncpy(buf, s, sizeof(buf) - 1);
  buf[sizeof(buf) - 1] = '\0';

  int count = 0;
  char *save = NULL;
  for (char *tok = strtok_r(buf, " \t", &save);
       (tok != NULL) && (count < max_pols);
       tok = strtok_r(NULL, " \t", &save)) {
    for (int i = 0; i < STOKESPARAMETER_COUNT; i++) {
      if ((st_strs[i] != NULL) && (strcmp(tok, st_strs[i]) == 0)) {
        out[count++] = (StokesParameter)i;
        break;
      }
    }
  }
  return count;
}

typedef enum {
  BOUNDARY_NEXT = 0,
  BOUNDARY_END,
  BOUNDARY_EOF
} BoundaryStatus;

/* Read text lines from fp until a line starting with "--<boundary>".
 * Returns dynamically allocated buffer (NUL-terminated).
 * If status_out is non-NULL, sets it to BOUNDARY_NEXT, BOUNDARY_END ("--<boundary>--"),
 * or BOUNDARY_EOF if EOF was reached before any boundary line.
 */
static char *read_until_boundary(FILE *fp, const char *boundary, BoundaryStatus *status_out) {
  BoundaryStatus status = BOUNDARY_EOF;
  size_t blen = strlen(boundary);
  size_t cap = 4096, len = 0;
  char *buf = (char *)malloc(cap);
  char line[4096];

  while (fgets(line, sizeof(line), fp) != NULL) {
    if ((line[0] == '-') && (line[1] == '-') &&
        (strncmp(line + 2, boundary, blen) == 0)) {
      if ((line[2 + blen] == '-') && (line[3 + blen] == '-')) {
        status = BOUNDARY_END;
      } else {
        status = BOUNDARY_NEXT;
      }
      break;
    }
    size_t l = strlen(line);
    if (len + l + 1 > cap) {
      while (len + l + 1 > cap) cap *= 2;
      buf = (char *)realloc(buf, cap);
    }
    memcpy(buf + len, line, l);
    len += l;
  }
  buf[len] = '\0';
  if (status_out) *status_out = status;
  return buf;
}

/* Advance fp past the next "--<boundary>" line.
 * Distinguishes BOUNDARY_NEXT ("--<boundary>"), BOUNDARY_END ("--<boundary>--"),
 * and BOUNDARY_EOF (unexpected EOF before any boundary line).
 */
static BoundaryStatus skip_to_next_boundary(FILE *fp, const char *boundary) {
  size_t blen = strlen(boundary);
  char line[4096];
  while (fgets(line, sizeof(line), fp) != NULL) {
    if ((line[0] == '-') && (line[1] == '-') &&
        (strncmp(line + 2, boundary, blen) == 0)) {
      if ((line[2 + blen] == '-') && (line[3 + blen] == '-')) {
        return BOUNDARY_END;
      }
      return BOUNDARY_NEXT;
    }
  }
  return BOUNDARY_EOF;
}

typedef struct {
  char content_type[256];
  char content_location[512];
  char boundary[128];
} MimePartHeaders;

/* Read MIME headers up to the blank line (or a "--" boundary if no blank line).
 * Sets *saw_boundary=true if a "--" line was encountered instead of a blank line.
 */
static bool read_mime_headers(FILE *fp, MimePartHeaders *hdr, bool *saw_boundary) {
  memset(hdr, 0, sizeof(*hdr));
  if (saw_boundary) *saw_boundary = false;
  char line[1024];
  while (fgets(line, sizeof(line), fp) != NULL) {
    trim_crlf(line);
    if (line[0] == '\0') {
      return true;
    }
    if ((line[0] == '-') && (line[1] == '-')) {
      if (saw_boundary) *saw_boundary = true;
      return true;
    }
    if (strncasecmp(line, "Content-Type:", 13) == 0) {
      strncpy(hdr->content_type, line + 13, sizeof(hdr->content_type) - 1);
      extract_boundary(line + 13, hdr->boundary, sizeof(hdr->boundary));
    } else if (strncasecmp(line, "Content-Location:", 17) == 0) {
      const char *v = line + 17;
      while (*v == ' ' || *v == '\t') v++;
      strncpy(hdr->content_location, v, sizeof(hdr->content_location) - 1);
    }
  }
  return false;
}

static xmlNodePtr xml_find_child(xmlNodePtr p, const char *name) {
  for (xmlNodePtr c = p->children; c != NULL; c = c->next) {
    if ((c->type == XML_ELEMENT_NODE) &&
        (strcmp((const char *)c->name, name) == 0)) {
      return c;
    }
  }
  return NULL;
}

static void parse_sdm_data_header(const char *xml_str, BdfHeader *hdr) {
  xmlDocPtr doc = xmlReadMemory(xml_str, (int)strlen(xml_str), "sdmDataHeader.xml",
                                NULL, XML_PARSE_NOBLANKS | XML_PARSE_NOERROR | XML_PARSE_NOWARNING);
  if (doc == NULL) return;
  xmlNodePtr root = xmlDocGetRootElement(doc);
  if (root == NULL) {
    xmlFreeDoc(doc);
    return;
  }

  const char *bb_strs[] = BASEBANDNAME_STRINGS;
  const char *ns_strs[] = NETSIDEBAND_STRINGS;
  const char *cm_strs[] = CORRELATIONMODE_DATASTRUCT_STRINGS;

  for (xmlNodePtr c = root->children; c != NULL; c = c->next) {
    if (c->type != XML_ELEMENT_NODE) continue;
    const char *nm = (const char *)c->name;
    xmlChar *txt = xmlNodeGetContent(c);
    if (strcmp(nm, "startTime") == 0 && txt) {
      hdr->start_time = strtoull((const char *)txt, NULL, 10);
    } else if (strcmp(nm, "numAntenna") == 0 && txt) {
      hdr->num_antenna = atoi((const char *)txt);
    } else if (strcmp(nm, "correlationMode") == 0 && txt) {
      for (int i = 0; i < CORRELATIONMODE_COUNT; i++) {
        if (strcmp((const char *)txt, cm_strs[i]) == 0) {
          hdr->correlation_mode = (CorrelationMode)i;
          break;
        }
      }
    } else if (strcmp(nm, "dataOID") == 0 && txt) {
      strncpy(hdr->data_oid, (const char *)txt, ASDMLIB_DATASET_STRING_LENGTH - 1);
    } else if (strcmp(nm, "dataStruct") == 0) {
      for (xmlNodePtr ds = c->children; ds != NULL; ds = ds->next) {
        if (ds->type != XML_ELEMENT_NODE) continue;
        const char *dsn = (const char *)ds->name;
        if (strcmp(dsn, "baseband") == 0) {
          xmlChar *bbname = xmlGetProp(ds, BAD_CAST "name");
          BasebandName bb = BASEBANDNAME_BB_1;
          if (bbname != NULL) {
            for (int i = 0; i < BASEBANDNAME_COUNT; i++) {
              if (strcmp((const char *)bbname, bb_strs[i]) == 0) {
                bb = (BasebandName)i;
                break;
              }
            }
            xmlFree(bbname);
          }
          for (xmlNodePtr sw = ds->children; sw != NULL; sw = sw->next) {
            if ((sw->type != XML_ELEMENT_NODE) ||
                (strcmp((const char *)sw->name, "spectralWindow") != 0)) {
              continue;
            }
            hdr->num_spw++;
            hdr->spws = (BdfSpwInfo *)realloc(
                hdr->spws, (size_t)hdr->num_spw * sizeof(BdfSpwInfo));
            BdfSpwInfo *info = &hdr->spws[hdr->num_spw - 1];
            memset(info, 0, sizeof(*info));
            info->sw_idx = hdr->num_spw - 1;
            info->swbb = bb;
            info->scale_factor = 1.0;

            xmlChar *p = NULL;
            if ((p = xmlGetProp(sw, BAD_CAST "sw")) != NULL) {
              info->sw_idx = atoi((const char *)p);
              xmlFree(p);
            }
            if ((p = xmlGetProp(sw, BAD_CAST "numSpectralPoint")) != NULL) {
              info->num_spectral_point = strtoul((const char *)p, NULL, 10);
              xmlFree(p);
            }
            if ((p = xmlGetProp(sw, BAD_CAST "numBin")) != NULL) {
              info->num_bin = atoi((const char *)p);
              xmlFree(p);
            }
            if ((p = xmlGetProp(sw, BAD_CAST "sideband")) != NULL) {
              for (int i = 0; i < NETSIDEBAND_COUNT; i++) {
                if (strcmp((const char *)p, ns_strs[i]) == 0) {
                  info->sideband = (NetSideband)i;
                  break;
                }
              }
              xmlFree(p);
            }
            if ((p = xmlGetProp(sw, BAD_CAST "scaleFactor")) != NULL) {
              info->scale_factor = strtod((const char *)p, NULL);
              xmlFree(p);
            }
            if ((p = xmlGetProp(sw, BAD_CAST "crossPolProducts")) != NULL) {
              info->num_cross_pol = parse_stokes_list(
                  (const char *)p, info->cross_pol_products, BDF_MAX_POLS);
              xmlFree(p);
            }
            if ((p = xmlGetProp(sw, BAD_CAST "sdPolProducts")) != NULL) {
              info->num_sd_pol = parse_stokes_list(
                  (const char *)p, info->sd_pol_products, BDF_MAX_POLS);
              xmlFree(p);
            }
          }
        } else if (strcmp(dsn, "crossData") == 0) {
          xmlChar *sz = xmlGetProp(ds, BAD_CAST "size");
          xmlChar *ax = xmlGetProp(ds, BAD_CAST "axes");
          xmlChar *tp = xmlGetProp(ds, BAD_CAST "type");
          if (sz) { hdr->cross_data_size = strtoull((const char *)sz, NULL, 10); xmlFree(sz); }
          if (ax) { hdr->num_axes_cross = parse_axes_list((const char *)ax, hdr->axes_cross, BDF_MAX_AXES); xmlFree(ax); }
          if (tp) {
            if (strcmp((const char *)tp, "INT16_TYPE") == 0) hdr->cross_data_type = CROSSDATATYPES_SCALED_SHORT;
            else if (strcmp((const char *)tp, "INT32_TYPE") == 0) hdr->cross_data_type = CROSSDATATYPES_SCALED_LONG;
            else hdr->cross_data_type = CROSSDATATYPES_FLOAT;
            xmlFree(tp);
          }
        } else if (strcmp(dsn, "autoData") == 0) {
          xmlChar *sz = xmlGetProp(ds, BAD_CAST "size");
          xmlChar *ax = xmlGetProp(ds, BAD_CAST "axes");
          if (sz) { hdr->auto_data_size = strtoull((const char *)sz, NULL, 10); xmlFree(sz); }
          if (ax) { hdr->num_axes_auto = parse_axes_list((const char *)ax, hdr->axes_auto, BDF_MAX_AXES); xmlFree(ax); }
        } else if (strcmp(dsn, "flags") == 0) {
          xmlChar *sz = xmlGetProp(ds, BAD_CAST "size");
          xmlChar *ax = xmlGetProp(ds, BAD_CAST "axes");
          if (sz) { hdr->flags_size = strtoull((const char *)sz, NULL, 10); xmlFree(sz); }
          if (ax) { hdr->num_axes_flags = parse_axes_list((const char *)ax, hdr->axes_flags, BDF_MAX_AXES); xmlFree(ax); }
        } else if (strcmp(dsn, "zeroLags") == 0) {
          xmlChar *sz = xmlGetProp(ds, BAD_CAST "size");
          if (sz) { hdr->zero_lags_size = strtoull((const char *)sz, NULL, 10); xmlFree(sz); }
        } else if (strcmp(dsn, "actualTimes") == 0) {
          xmlChar *sz = xmlGetProp(ds, BAD_CAST "size");
          if (sz) { hdr->actual_times_size = strtoull((const char *)sz, NULL, 10); xmlFree(sz); }
        } else if (strcmp(dsn, "actualDurations") == 0) {
          xmlChar *sz = xmlGetProp(ds, BAD_CAST "size");
          if (sz) { hdr->actual_durations_size = strtoull((const char *)sz, NULL, 10); xmlFree(sz); }
        }
      }
    }
    if (txt) xmlFree(txt);
  }
  xmlFreeDoc(doc);
}

static void parse_subset_header(const char *xml_str, BdfIntegration *integ) {
  xmlDocPtr doc = xmlReadMemory(xml_str, (int)strlen(xml_str), "desc.xml",
                                NULL, XML_PARSE_NOBLANKS | XML_PARSE_NOERROR | XML_PARSE_NOWARNING);
  if (doc == NULL) return;
  xmlNodePtr root = xmlDocGetRootElement(doc);
  if (root != NULL) {
    xmlNodePtr spt = xml_find_child(root, "schedulePeriodTime");
    if (spt != NULL) {
      xmlNodePtr tn = xml_find_child(spt, "time");
      xmlNodePtr in = xml_find_child(spt, "interval");
      if (tn != NULL) {
        xmlChar *t = xmlNodeGetContent(tn);
        if (t) { integ->mid_time = strtoull((const char *)t, NULL, 10); xmlFree(t); }
      }
      if (in != NULL) {
        xmlChar *iv = xmlNodeGetContent(in);
        if (iv) { integ->interval_ns = strtoll((const char *)iv, NULL, 10); xmlFree(iv); }
      }
    }
  }
  xmlFreeDoc(doc);
}

/* -------------------------------------------------------------------------- */
/* Public BDF reader API                                                      */
/* -------------------------------------------------------------------------- */

BdfReader *bdf_reader_open(DataSet *dataset, const char *data_uid_entity_id,
                           BdfHeader *hdr_out, asdmlib_err *error) {
  if ((dataset == NULL) || (data_uid_entity_id == NULL)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_NULL_DATASET_PROVIDED);
    return NULL;
  }

  /* Construct ASDMBinary filename: replace ':' and '/' with '_' */
  char fname[ASDMLIB_DATASET_DIRECTORY_LENGTH];
  size_t len = strlen(data_uid_entity_id);
  if (len >= sizeof(fname)) len = sizeof(fname) - 1;
  for (size_t i = 0; i < len; i++) {
    char c = data_uid_entity_id[i];
    fname[i] = (c == ':' || c == '/') ? '_' : c;
  }
  fname[len] = '\0';

  char dirpath[3 * ASDMLIB_DATASET_DIRECTORY_LENGTH];
  char fullpath[4 * ASDMLIB_DATASET_DIRECTORY_LENGTH];
  dataset_full_path(dirpath, dataset, error);
  snprintf(fullpath, sizeof(fullpath), "%s/%s/%s",
           dirpath, ASDMLIB_DATASET_BINARY_DIRECTORY_NAME, fname);

  FILE *fp = fopen(fullpath, "rb");
  if (fp == NULL) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_DATASET_TABLE_NOT_FOUND);
    return NULL;
  }

  BdfReader *reader = NULL;
  CALLOC(reader, 1);
  reader->fp = fp;

  /* Read outer MIME headers */
  MimePartHeaders outer_hdr;
  bool saw_b = false;
  if (!read_mime_headers(fp, &outer_hdr, &saw_b) || (outer_hdr.boundary[0] == '\0')) {
    fclose(fp);
    FREE(reader);
    return NULL;
  }
  strncpy(reader->boundary1, outer_hdr.boundary, sizeof(reader->boundary1) - 1);

  /* Advance to Part 1 (sdmDataHeader.xml) */
  if (!saw_b && skip_to_next_boundary(fp, reader->boundary1) != BOUNDARY_NEXT) {
    fclose(fp);
    FREE(reader);
    return NULL;
  }
  MimePartHeaders part1_hdr;
  if (!read_mime_headers(fp, &part1_hdr, NULL)) {
    fclose(fp);
    FREE(reader);
    return NULL;
  }
  BoundaryStatus b1_status = BOUNDARY_EOF;
  char *hdr_xml = read_until_boundary(fp, reader->boundary1, &b1_status);
  if (b1_status == BOUNDARY_EOF) {
    free(hdr_xml);
    fclose(fp);
    FREE(reader);
    return NULL;
  }
  parse_sdm_data_header(hdr_xml, &reader->header);
  free(hdr_xml);
  reader->eof_reached = (b1_status == BOUNDARY_END);

  if (hdr_out != NULL) {
    *hdr_out = reader->header;
  }
  return reader;
}

bool bdf_reader_next_integration(BdfReader *reader, BdfIntegration *integ_out,
                                 asdmlib_err *error) {
  asdm_init_error(error);
  if ((reader == NULL) || (reader->fp == NULL) || reader->eof_reached) {
    return false;
  }
  memset(integ_out, 0, sizeof(*integ_out));

  /* Read the integration's outer MIME part headers (multipart/related) */
  MimePartHeaders part_hdr;
  bool saw_b2 = false;
  if (!read_mime_headers(reader->fp, &part_hdr, &saw_b2) || (part_hdr.boundary[0] == '\0')) {
    reader->eof_reached = true;
    return false;
  }

  const char *b2 = part_hdr.boundary;
  if (!saw_b2) {
    BoundaryStatus b2_start = skip_to_next_boundary(reader->fp, b2);
    if (b2_start == BOUNDARY_EOF) {
      ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
      reader->eof_reached = true;
      return false;
    }
    if (b2_start == BOUNDARY_END) {
      reader->eof_reached = true;
      return false;
    }
  }

  while (true) {
    MimePartHeaders sub_hdr;
    if (!read_mime_headers(reader->fp, &sub_hdr, NULL)) {
      bdf_integration_free(integ_out);
      ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
      reader->eof_reached = true;
      return false;
    }

    if (strstr(sub_hdr.content_type, "text/xml") != NULL) {
      BoundaryStatus b2_status = BOUNDARY_EOF;
      char *sub_xml = read_until_boundary(reader->fp, b2, &b2_status);
      parse_subset_header(sub_xml, integ_out);
      free(sub_xml);
      if (b2_status == BOUNDARY_EOF) {
        bdf_integration_free(integ_out);
        ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
        reader->eof_reached = true;
        return false;
      }
      if (b2_status == BOUNDARY_END) break;
      continue;
    }

    /* Binary sub-part: determine exact byte count from header */
    const char *loc = sub_hdr.content_location;
    if (strstr(loc, "crossData.bin") != NULL) {
      size_t n = reader->header.cross_data_size;
      if (n > 0) {
        integ_out->cross_data = (float *)malloc(n * sizeof(float));
        if (integ_out->cross_data == NULL) {
          bdf_integration_free(integ_out);
          ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
          reader->eof_reached = true;
          return false;
        }
        size_t got = 0;
        if (reader->header.cross_data_type == CROSSDATATYPES_SCALED_SHORT) {
          short *tmp = (short *)malloc(n * sizeof(short));
          if (tmp == NULL) {
            bdf_integration_free(integ_out);
            ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
            reader->eof_reached = true;
            return false;
          }
          got = fread(tmp, sizeof(short), n, reader->fp);
          for (size_t i = 0; i < got; i++) integ_out->cross_data[i] = (float)tmp[i];
          free(tmp);
        } else if (reader->header.cross_data_type == CROSSDATATYPES_SCALED_LONG) {
          int *tmp = (int *)malloc(n * sizeof(int));
          if (tmp == NULL) {
            bdf_integration_free(integ_out);
            ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
            reader->eof_reached = true;
            return false;
          }
          got = fread(tmp, sizeof(int), n, reader->fp);
          for (size_t i = 0; i < got; i++) integ_out->cross_data[i] = (float)tmp[i];
          free(tmp);
        } else {
          got = fread(integ_out->cross_data, sizeof(float), n, reader->fp);
        }
        if (got != n) {
          bdf_integration_free(integ_out);
          ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
          reader->eof_reached = true;
          return false;
        }
        integ_out->cross_num_floats = got;
      }
    } else if (strstr(loc, "autoData.bin") != NULL) {
      size_t n = reader->header.auto_data_size;
      if (n > 0) {
        integ_out->auto_data = (float *)malloc(n * sizeof(float));
        if (integ_out->auto_data == NULL) {
          bdf_integration_free(integ_out);
          ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
          reader->eof_reached = true;
          return false;
        }
        size_t got = fread(integ_out->auto_data, sizeof(float), n, reader->fp);
        if (got != n) {
          bdf_integration_free(integ_out);
          ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
          reader->eof_reached = true;
          return false;
        }
        integ_out->auto_num_floats = got;
      }
    } else if (strstr(loc, "zeroLags.bin") != NULL) {
      size_t n = reader->header.zero_lags_size;
      if (n > 0) {
        if (fseek(reader->fp, (long)(n * sizeof(float)), SEEK_CUR) != 0) {
          bdf_integration_free(integ_out);
          ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
          reader->eof_reached = true;
          return false;
        }
      }
    } else if (strstr(loc, "flags.bin") != NULL) {
      size_t n = reader->header.flags_size;
      if (n > 0) {
        integ_out->flags = (int32_t *)malloc(n * sizeof(int32_t));
        if (integ_out->flags == NULL) {
          bdf_integration_free(integ_out);
          ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
          reader->eof_reached = true;
          return false;
        }
        size_t got = fread(integ_out->flags, sizeof(int32_t), n, reader->fp);
        if (got != n) {
          bdf_integration_free(integ_out);
          ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
          reader->eof_reached = true;
          return false;
        }
        integ_out->flags_num = got;
      }
    } else if (strstr(loc, "actualTimes.bin") != NULL) {
      size_t n = reader->header.actual_times_size;
      if (n > 0) {
        integ_out->actual_times = (ArrayTime *)malloc(n * sizeof(ArrayTime));
        if (integ_out->actual_times == NULL) {
          bdf_integration_free(integ_out);
          ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
          reader->eof_reached = true;
          return false;
        }
        size_t got = fread(integ_out->actual_times, sizeof(ArrayTime), n, reader->fp);
        if (got != n) {
          bdf_integration_free(integ_out);
          ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
          reader->eof_reached = true;
          return false;
        }
        integ_out->actual_times_num = got;
      }
    } else if (strstr(loc, "actualDurations.bin") != NULL) {
      size_t n = reader->header.actual_durations_size;
      if (n > 0) {
        integ_out->actual_durations = (ArrayTime *)malloc(n * sizeof(ArrayTime));
        if (integ_out->actual_durations == NULL) {
          bdf_integration_free(integ_out);
          ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
          reader->eof_reached = true;
          return false;
        }
        size_t got = fread(integ_out->actual_durations, sizeof(ArrayTime), n, reader->fp);
        if (got != n) {
          bdf_integration_free(integ_out);
          ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
          reader->eof_reached = true;
          return false;
        }
        integ_out->actual_durations_num = got;
      }
    }

    BoundaryStatus b2_status = skip_to_next_boundary(reader->fp, b2);
    if (b2_status == BOUNDARY_EOF) {
      bdf_integration_free(integ_out);
      ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
      reader->eof_reached = true;
      return false;
    }
    if (b2_status == BOUNDARY_END) {
      break;
    }
  }

  /* Reject integrations missing binary payloads that sdmDataHeader.xml declared */
  if ((reader->header.flags_size > 0 && integ_out->flags == NULL) ||
      (reader->header.cross_data_size > 0 &&
       reader->header.correlation_mode != CORRELATIONMODE_AUTO_ONLY &&
       integ_out->cross_data == NULL) ||
      (reader->header.auto_data_size > 0 &&
       reader->header.correlation_mode != CORRELATIONMODE_CROSS_ONLY &&
       integ_out->auto_data == NULL)) {
    bdf_integration_free(integ_out);
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
    reader->eof_reached = true;
    return false;
  }

  /* Advance outer boundary1 to position at start of next integration or clean closing boundary */
  BoundaryStatus b1_status = skip_to_next_boundary(reader->fp, reader->boundary1);
  if (b1_status == BOUNDARY_EOF) {
    bdf_integration_free(integ_out);
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_BLOB_READ_FAIL);
    reader->eof_reached = true;
    return false;
  }
  if (b1_status == BOUNDARY_END) {
    reader->eof_reached = true;
  }
  return true;
}

void bdf_integration_free(BdfIntegration *integ) {
  if (integ == NULL) return;
  free(integ->cross_data);
  free(integ->auto_data);
  free(integ->flags);
  free(integ->actual_times);
  free(integ->actual_durations);
  memset(integ, 0, sizeof(*integ));
}

void bdf_header_free(BdfHeader *hdr) {
  if (hdr == NULL) return;
  free(hdr->spws);
  memset(hdr, 0, sizeof(*hdr));
}

void bdf_reader_close(BdfReader *reader) {
  if (reader == NULL) return;
  if (reader->fp != NULL) {
    fclose(reader->fp);
  }
  bdf_header_free(&reader->header);
  FREE(reader);
}
