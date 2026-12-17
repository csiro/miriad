/************************************************************************/
//= asdmlod -- Load BIGCAT/ATCA ASDM visibility data into Miriad.
//& jbs
//: data transfer
//+
//        ASDMLOD is a Miriad task that converts an ALMA/ATCA Science Data
//        Model (ASDM) dataset (such as those written by BIGCAT's atasdm
//        library) into a Miriad visibility dataset.
//
//@ in
//        The input ASDM dataset directories (containing raw/ASDM.xml or
//        ASDM.xml). Several names can be given (comma-separated or
//        wildcards). No default.
//
//@ out
//        The name of the output Miriad visibility dataset. No default.
//
//@ ifsel
//        Comma-separated list of 1-based spectral window (IF) indices to
//        select. Default is to load all spectral windows.
//
//@ options
//        Task enrichment options. Minimum match is active:
//          noauto    Discard autocorrelation data.
//          notsys    Do not attach SysCal / SysPower system temperatures.
//          nozoom    Discard zoom spectral windows (load continuum only).
//          nomerge   Do not merge contiguous continuum subbands into single IFs.
//          bary      Use the barycentre as the velocity rest frame. The
//                    default is to use the LSR frame.
//--
/************************************************************************/

#include <ctype.h>
#include <math.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "maxdimc.h"
#include "miriad.h"
#include "asdm/asdm.h"
#include "include/dataset.h"
#include "include/errors.h"
#include "sofa.h"
#include "tables/readers.h"

#define C_M_S 299792458.0
#define ATCA_LAT_RAD (-30.3128846 * M_PI / 180.0)
#define ATCA_LON_RAD (149.5501388 * M_PI / 180.0)
#define ATCA_HEIGHT_M 237.0
#define MAX_BDF_SPW 512
#define MAX_ANT 64
#define MAX_POL 4
#define MAX_INPUTS 256

static void sph2lmn(double ra, double dec, double lmn[3]) {
  lmn[0] = cos(ra) * cos(dec);
  lmn[1] = sin(ra) * cos(dec);
  lmn[2] = sin(dec);
}

static void vsite_vel(double phi, double st, double vel[3]) {
  const double espeed = 0.4655;
  vel[0] = -espeed * cos(phi) * sin(st);
  vel[1] =  espeed * cos(phi) * cos(st);
  vel[2] =  0.0;
}

static void vearth_vel(double jday, double vel[3]) {
  const double twopi = 6.28318530718;
  const double speed = 1.9913e-7;
  const double semb = 8.31e-11;
  const double aukm = 149.597870e6;
  const double j1901 = 2415385.5;

  int quad = (int)(jday - j1901) / 1461;
  int iy = (int)(jday - j1901 - 1461 * quad) / 365;
  double day = jday - j1901 - 1461 * quad - 365 * iy + 1.0;

  iy = 4 * quad + iy + 1;
  double yf = (4.0 * day - 4.0 * (1 / ((iy % 4) + 1)) - (iy % 4) - 2.0) / 1461.0;
  double t = iy + yf;

  double elm = fmod(4.881628 + twopi * yf + 0.00013420 * t, twopi);
  double gamma = 4.908230 + 3.0005e-4 * t;
  double em = elm - gamma;
  double eps0 = 0.40931975 - 2.27e-6 * t;
  double e = 0.016751 - 4.2e-7 * t;
  double esq = e * e;
  double v = em + 2.0 * e * sin(em) + 1.25 * esq * sin(2.0 * em);
  double elt = v + gamma;
  double elmm = fmod(4.72 + 83.9971 * t, twopi);

  double coselt = cos(elt);
  double sineps = sin(eps0);
  double coseps = cos(eps0);
  double w2 = -speed * (coselt + e * cos(gamma));
  double selmm = sin(elmm);
  double celmm = cos(elmm);

  vel[0] = aukm * (speed * (sin(elt) + e * sin(gamma)) + semb * selmm);
  vel[1] = aukm * (w2 - semb * celmm) * coseps;
  vel[2] = aukm * w2 * sineps;
}

/* Compute radial velocity (km/s) of the observatory in the direction of the
 * source with respect to LSR (dolsr=true) or the barycentre (dolsr=false),
 * matching atlod's VelRad. */
static double compute_veldop(bool dolsr, double jday, double raapp, double decapp,
                             double raepo, double decepo, double lst, double lat) {
  double lmnapp[3], velsite[3], velearth[3];
  sph2lmn(raapp, decapp, lmnapp);
  vsite_vel(lat, lst, velsite);
  vearth_vel(jday, velearth);

  double vel = 0.0;
  for (int i = 0; i < 3; i++) {
    vel -= (velsite[i] + velearth[i]) * lmnapp[i];
  }

  if (dolsr) {
    static const double velsun[3] = { -0.29000, 17.31726, -10.00141 };
    double lmn2000[3];
    sph2lmn(raepo, decepo, lmn2000);
    for (int i = 0; i < 3; i++) {
      vel += lmn2000[i] * velsun[i];
    }
  }

  return vel;
}

/* Miriad tasks (e.g. uvlist) use 32-char buffers for string uv variables,
 * and uvgetvr_c requires length + 1 <= bufsize (for NUL termination), so max 31 chars. */
static void put_uv_str(int tno, const char *name, const char *val) {
  char buf[32];
  snprintf(buf, sizeof(buf), "%.31s", (val != NULL) ? val : "");
  uvputvra_c(tno, name, buf);
}

static void decimal_to_base62(unsigned long long decimal_num, char *out,
                              size_t out_size) {
  static const char base62[] =
      "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ";
  if (out_size == 0) return;
  if (decimal_num == 0) {
    snprintf(out, out_size, "0");
    return;
  }
  char tmp[32];
  size_t len = 0;
  while (decimal_num > 0 && len < sizeof(tmp)) {
    tmp[len++] = base62[decimal_num % 62ULL];
    decimal_num /= 62ULL;
  }
  size_t n = (len < out_size - 1) ? len : (out_size - 1);
  for (size_t i = 0; i < n; i++) {
    out[i] = tmp[len - 1 - i];
  }
  out[n] = '\0';
}

/* Reverse add_schedulingblock_summary's "uid://ATCA/X%llx/X%llx" encoding. */
static bool decode_atca_project_uid(const char *uid, char *semester_out,
                                    size_t semester_size, char *project_out,
                                    size_t project_size) {
  if (uid == NULL) return false;
  unsigned long long sem_dec = 0, proj_dec = 0;
  if (sscanf(uid, "uid://ATCA/X%llx/X%llx", &sem_dec, &proj_dec) != 2) {
    return false;
  }
  decimal_to_base62(sem_dec, semester_out, semester_size);
  decimal_to_base62(proj_dec, project_out, project_size);
  return true;
}

static int stokes_to_miriad_pol(StokesParameter s) {
  switch (s) {
    case STOKESPARAMETER_I:  return 1;
    case STOKESPARAMETER_Q:  return 2;
    case STOKESPARAMETER_U:  return 3;
    case STOKESPARAMETER_V:  return 4;
    case STOKESPARAMETER_RR: return -1;
    case STOKESPARAMETER_LL: return -2;
    case STOKESPARAMETER_RL: return -3;
    case STOKESPARAMETER_LR: return -4;
    case STOKESPARAMETER_XX: return -5;
    case STOKESPARAMETER_YY: return -6;
    case STOKESPARAMETER_XY: return -7;
    case STOKESPARAMETER_YX: return -8;
    default:                 return -5;
  }
}

static StationTable *find_station(DataSet *ds, int station_id) {
  for (StationTable *s = ds->asdm.station_table_head; s != NULL; s = s->next) {
    if (s->stationId.id == station_id) return s;
  }
  return NULL;
}

static ConfigDescriptionTable *find_configdesc(DataSet *ds, int cd_id) {
  for (ConfigDescriptionTable *c = ds->asdm.configdescription_table_head; c != NULL; c = c->next) {
    if (c->configDescriptionId.id == cd_id) return c;
  }
  return NULL;
}

static DataDescriptionTable *find_datadesc(DataSet *ds, int dd_id) {
  for (DataDescriptionTable *d = ds->asdm.datadescription_table_head; d != NULL; d = d->next) {
    if (d->dataDescriptionId.id == dd_id) return d;
  }
  return NULL;
}

static SpectralWindowTable *find_spw(DataSet *ds, int sw_id) {
  for (SpectralWindowTable *s = ds->asdm.spectralwindow_table_head; s != NULL; s = s->next) {
    if (s->spectralWindowId.id == sw_id) return s;
  }
  return NULL;
}

static PolarizationTable *find_pol(DataSet *ds, int pol_id) {
  for (PolarizationTable *p = ds->asdm.polarization_table_head; p != NULL; p = p->next) {
    if (p->polarizationId.id == pol_id) return p;
  }
  return NULL;
}

static FieldTable *find_field(DataSet *ds, int field_id) {
  for (FieldTable *f = ds->asdm.field_table_head; f != NULL; f = f->next) {
    if (f->fieldId.id == field_id) return f;
  }
  return NULL;
}

static SourceTable *find_source(DataSet *ds, int source_id) {
  for (SourceTable *s = ds->asdm.source_table_head; s != NULL; s = s->next) {
    if (s->sourceId == source_id) return s;
  }
  return NULL;
}

static ScanTable *find_scan(DataSet *ds, int scan_number) {
  for (ScanTable *s = ds->asdm.scan_table_head; s != NULL; s = s->next) {
    if (s->scanNumber == scan_number) return s;
  }
  return NULL;
}

static const char *scan_intent_string(ScanIntent intent) {
  static const char *names[] = SCANINTENT_STRINGS;
  if ((int)intent >= 0 && (int)intent < SCANINTENT_COUNT) {
    return names[(int)intent];
  }
  return "UNSPECIFIED";
}

static void dataset_basename(const char *path, char *out, size_t out_size) {
  if (out_size == 0) return;
  if (path == NULL || path[0] == '\0') {
    out[0] = '\0';
    return;
  }
  size_t end = strlen(path);
  while (end > 1 && path[end - 1] == '/') {
    end--;
  }
  size_t start = end;
  while (start > 0 && path[start - 1] != '/') {
    start--;
  }
  size_t len = end - start;
  if (len >= out_size) len = out_size - 1;
  memcpy(out, path + start, len);
  out[len] = '\0';
}

static bool spw_selected(int idx1, const bool *sel_mask, bool has_sel) {
  if (!has_sel) return true;
  if (idx1 < 1 || idx1 > MAX_BDF_SPW) return false;
  return sel_mask[idx1];
}

/* Compute flat element index in BDF crossData / autoData / flags.
 * Handles variable-length SPWs by treating (SPW, SPP) as a single flat
 * channel axis of length total_bdf_chan at position flat_chan = spw_offset[spw] + ch.
 */
static size_t bdf_flat_index(const AxisName *axes, int n_axes,
                             int n_bal_or_ant, int total_bdf_chan, int n_pol,
                             int bal_ant_idx, int flat_chan, int pol_idx,
                             bool has_pol_axis) {
  size_t idx = 0;
  bool seen_spw_or_spp = false;
  for (int a = 0; a < n_axes; a++) {
    int len = 1;
    int pos = 0;
    switch (axes[a]) {
      case AXISNAME_TIM:
      case AXISNAME_BAB:
      case AXISNAME_BIN:
      case AXISNAME_APC:
        len = 1; pos = 0;
        break;
      case AXISNAME_BAL:
      case AXISNAME_ANT:
      case AXISNAME_BALANT:
        len = n_bal_or_ant; pos = bal_ant_idx;
        break;
      case AXISNAME_SPW:
      case AXISNAME_SPP:
        if (seen_spw_or_spp) {
          continue;
        }
        seen_spw_or_spp = true;
        len = total_bdf_chan;
        pos = flat_chan;
        break;
      case AXISNAME_POL:
        if (!has_pol_axis) continue;
        len = n_pol; pos = pol_idx;
        break;
      default:
        len = 1; pos = 0;
        break;
    }
    idx = idx * (size_t)len + (size_t)pos;
  }
  return idx;
}

static int parse_antenna_number(const char *name, int fallback_id_plus_1) {
  if (name != NULL && name[0] != '\0') {
    const char *p = name + strlen(name);
    while (p > name && isdigit((unsigned char)*(p - 1))) {
      p--;
    }
    if (*p != '\0') {
      int num = atoi(p);
      if (num > 0 && num <= MAX_ANT) return num;
    }
  }
  return fallback_id_plus_1;
}

static bool flags_use_ant_axis(const AxisName *axes, int n_axes) {
  for (int a = 0; a < n_axes; a++) {
    if (axes[a] == AXISNAME_ANT) return true;
    if (axes[a] == AXISNAME_BAL || axes[a] == AXISNAME_BALANT) return false;
  }
  return false;
}

typedef struct {
  int bdf_sw;
  int nchan;
  int chan_offset_in_bdf;
  double start_hz;
  double step_hz;
  double ref_hz;
  BasebandName baseband;
  bool is_zoom;
} SelectedSpwSlice;

typedef struct {
  int n_slices;
  int slice_idx[MAX_BDF_SPW];
  int total_chan;
  double start_hz;
  double step_hz;
  double ref_hz;
  BasebandName baseband;
  bool is_zoom;
} MiriadWindow;

int main(int argc, char *argv[]) {
  char *in_paths[MAX_INPUTS];
  int n_inputs = 0;
  char in_buf[1024] = "";
  char out_path[1024] = "";
  char ifsel_str[256] = "";
  char options_str[256] = "";

  keyini_c(argc, argv);
  while (n_inputs < MAX_INPUTS) {
    keyf_c("in", in_buf, "");
    if (in_buf[0] == '\0') break;
    in_paths[n_inputs++] = strdup(in_buf);
  }
  keya_c("out", out_path, "");
  keya_c("ifsel", ifsel_str, "");
  keya_c("options", options_str, "");
  keyfin_c();

  if (n_inputs == 0 || out_path[0] == '\0') {
    bug_c('f', "Both 'in' and 'out' parameters must be specified.");
  }

  bool noauto = (strstr(options_str, "noauto") != NULL);
  bool notsys = (strstr(options_str, "notsys") != NULL);
  bool nozoom = (strstr(options_str, "nozoom") != NULL);
  bool nomerge = (strstr(options_str, "nomerge") != NULL);
  bool bary = (strstr(options_str, "bary") != NULL);

  bool sel_mask[MAX_BDF_SPW + 1];
  memset(sel_mask, 0, sizeof(sel_mask));
  bool has_sel = false;
  if (ifsel_str[0] != '\0') {
    has_sel = true;
    char *tok = strtok(ifsel_str, ", ");
    while (tok != NULL) {
      int v = atoi(tok);
      if (v >= 1 && v <= MAX_BDF_SPW) sel_mask[v] = true;
      tok = strtok(NULL, ", ");
    }
  }

  int tno = 0;
  uvopen_c(&tno, out_path, "new");
  uvset_c(tno, "corr", "r", 0, 0.0, 0.0, 0.0);
  uvset_c(tno, "preamble", "uvw/time/baseline", 0, 0.0, 0.0, 0.0);

  int total_records = 0;
  for (int in_idx = 0; in_idx < n_inputs; in_idx++) {
    asdmlib_err err;
    memset(&err, 0, sizeof(err));
    int ds_fd = dataset_open_read(in_paths[in_idx], &err);
    if (ds_fd < 0) {
      bug_c('f', "Failed to open ASDM dataset.");
    }
    DataSet *ds = dataset_get(ds_fd, &err);
    if (ds == NULL) {
      bug_c('f', "Failed to access ASDM dataset structure.");
    }

  /* Telescope & site metadata */
  const char *telescop = (ds->telescope_name[0] != '\0') ? ds->telescope_name : "ATCA";
  const char *observer = "BIGCAT";
  const char *project = "BIGCAT";
  char decoded_semester[32] = "";
  char decoded_project[32] = "";
  char ds_name[256] = "";
  dataset_basename(in_paths[in_idx], ds_name, sizeof(ds_name));
  const char *sctype = "UNSPECIFIED";
  if (ds->asdm.execblock_table_head != NULL) {
    ExecBlockTable *eb = ds->asdm.execblock_table_head;
    if (eb->telescopeName[0] != '\0') telescop = eb->telescopeName;
    if (eb->observerName[0] != '\0') observer = eb->observerName;
    if (eb->projectUID.entity_uid[0] != '\0') {
      if (decode_atca_project_uid(eb->projectUID.entity_uid,
                                  decoded_semester, sizeof(decoded_semester),
                                  decoded_project, sizeof(decoded_project))) {
        project = decoded_project;
      } else {
        project = eb->projectUID.entity_uid;
      }
    }
  }

  float epoch_f = 2000.0f;
  float vsource_f = 0.0f;
  float veldop_f = 0.0f;
  float jyperk_f = 13.0f;
  float evector_f = (float)(M_PI / 4.0);
  float smonrms_f = 150.0f;
  double lat_d = ATCA_LAT_RAD;
  double lon_d = ATCA_LON_RAD;
  double height_d = ATCA_HEIGHT_M;
  int mount_i = 0;
  int nbin_i = 1;
  int bin_i = 1;

  uvputvrr_c(tno, "epoch", &epoch_f, 1);
  uvputvrr_c(tno, "vsource", &vsource_f, 1);
  uvputvrr_c(tno, "veldop", &veldop_f, 1);
  uvputvrd_c(tno, "latitud", &lat_d, 1);
  uvputvrd_c(tno, "longitu", &lon_d, 1);
  uvputvrd_c(tno, "height", &height_d, 1);
  uvputvrr_c(tno, "evector", &evector_f, 1);
  uvputvri_c(tno, "mount", &mount_i, 1);
  put_uv_str(tno, "veltype", bary ? "VELO-HEL" : "VELO-LSR");
  put_uv_str(tno, "telescop", telescop);
  put_uv_str(tno, "instrume", "BIGCAT");
  put_uv_str(tno, "observer", observer);
  put_uv_str(tno, "project", project);
  put_uv_str(tno, "sctype", sctype);
  if (ds_name[0] != '\0') {
    put_uv_str(tno, "name", ds_name);
  }
  uvputvrr_c(tno, "jyperk", &jyperk_f, 1);
  uvputvrr_c(tno, "smonrms", &smonrms_f, 1);
  uvputvri_c(tno, "nbin", &nbin_i, 1);
  uvputvri_c(tno, "bin", &bin_i, 1);

  /* Reference XYZ at ATCA Narrabri via SOFA */
  double xyzref[3] = {0.0, 0.0, 0.0};
  iauGd2gc(1, lon_d, lat_d, height_d, xyzref);
  double r_xy = hypot(xyzref[0], xyzref[1]);
  double cost = (r_xy > 0.0) ? xyzref[0] / r_xy : 1.0;
  double sint = (r_xy > 0.0) ? xyzref[1] / r_xy : 0.0;
  double z0 = xyzref[2];

  /* Build antenna table indexed by Miriad antenna number (1..nants) from Antenna.name */
  int nants = 0;
  int n_ant_rows = 0;
  int ant_ids[MAX_ANT];
  int ant_miriad_num[MAX_ANT];
  double ant_xyz[MAX_ANT][3];
  double ant_xyz_by_num[MAX_ANT][3];
  memset(ant_xyz_by_num, 0, sizeof(ant_xyz_by_num));
  for (AntennaTable *a = ds->asdm.antenna_table_head; a != NULL && n_ant_rows < MAX_ANT; a = a->next) {
    StationTable *st = find_station(ds, a->stationId.id);
    int mnum = parse_antenna_number(a->name, a->antennaId.id + 1);
    ant_ids[n_ant_rows] = a->antennaId.id;
    ant_miriad_num[n_ant_rows] = mnum;
    for (int k = 0; k < 3; k++) {
      ant_xyz[n_ant_rows][k] = a->position[k] + (st ? st->position[k] : 0.0);
      if (mnum >= 1 && mnum <= MAX_ANT) {
        ant_xyz_by_num[mnum - 1][k] = ant_xyz[n_ant_rows][k];
      }
    }
    if (mnum > nants) nants = mnum;
    n_ant_rows++;
  }
  if (nants > 0) {
    double antpos[3 * MAX_ANT];
    double ns_per_m = 1e9 / C_M_S;
    for (int i = 0; i < nants; i++) {
      double x = ant_xyz_by_num[i][0], y = ant_xyz_by_num[i][1], z = ant_xyz_by_num[i][2];
      if (fabs(x) + fabs(y) + fabs(z) == 0.0) {
        antpos[i] = antpos[i + nants] = antpos[i + 2 * nants] = 999999.0;
      } else {
        antpos[i]             = ns_per_m * (x * cost + y * sint - r_xy);
        antpos[i + nants]     = ns_per_m * (-x * sint + y * cost);
        antpos[i + 2 * nants] = ns_per_m * (z - z0);
      }
    }
    uvputvri_c(tno, "nants", &nants, 1);
    uvputvrd_c(tno, "antpos", antpos, 3 * nants);
  }

  /* Process each MainTable row (each subscan / BDF file) */
  for (MainTable *mrow = ds->asdm.main_table_head; mrow != NULL; mrow = mrow->next) {
    ConfigDescriptionTable *cd = find_configdesc(ds, mrow->configDescriptionId.id);
    if (cd == NULL) continue;

    /* Map ConfigDescription antennas to our ant_xyz indices and Miriad antenna numbers */
    int cd_nant = cd->numAntenna;
    int cd_ant_idx[MAX_ANT];
    int cd_miriad_ant[MAX_ANT];
    for (int i = 0; i < cd_nant && i < MAX_ANT; i++) {
      cd_ant_idx[i] = i;
      cd_miriad_ant[i] = cd->antennaId[i].id + 1;
      for (int j = 0; j < n_ant_rows; j++) {
        if (ant_ids[j] == cd->antennaId[i].id) {
          cd_ant_idx[i] = j;
          cd_miriad_ant[i] = ant_miriad_num[j];
          break;
        }
      }
    }

    /* Open BDF file first so we know exact per-SPW channel counts & offsets */
    BdfHeader bhdr;
    BdfReader *br = bdf_reader_open(ds, mrow->dataUID.entity_uid, &bhdr, &err);
    if (br == NULL) {
      memset(&err, 0, sizeof(err));
      continue;
    }

    int bdf_chan_offsets[MAX_BDF_SPW];
    int total_bdf_chan = 0;
    for (int s = 0; s < bhdr.num_spw && s < MAX_BDF_SPW; s++) {
      bdf_chan_offsets[s] = total_bdf_chan;
      total_bdf_chan += (int)bhdr.spws[s].num_spectral_point;
    }

    /* Collect selected SPW slices */
    SelectedSpwSlice slices[MAX_BDF_SPW];
    int n_slices = 0;
    PolarizationTable *pol_tbl = NULL;

    for (int d = 0; d < cd->numDataDescription && n_slices < MAX_BDF_SPW; d++) {
      DataDescriptionTable *dd = find_datadesc(ds, cd->dataDescriptionId[d].id);
      if (dd == NULL || dd->dataDescriptionType != DATADESCRIPTION_TYPE_POLARIZATION) continue;
      SpectralWindowTable *sw = find_spw(ds, dd->spectralWindowId.id);
      if (sw == NULL) continue;
      if (pol_tbl == NULL) pol_tbl = find_pol(ds, dd->polarizationId.id);

      bool is_zoom = (strstr(sw->name, "zoom") != NULL || strstr(sw->name, "ZOOM") != NULL);
      if (nozoom && is_zoom) continue;
      if (!spw_selected(d + 1, sel_mask, has_sel)) continue;

      int nc = (int)sw->numChan;
      double step_hz = sw->chanFreqStep;
      if (step_hz == 0.0 && sw->numChan > 1) {
        step_hz = sw->totBandwidth / (double)(sw->numChan - 1);
      }
      double start_hz = (sw->chanFreqArray != NULL) ? sw->chanFreqArray[0] : sw->chanFreqStart;
      if (start_hz == 0.0) start_hz = sw->refFreq;

      slices[n_slices].bdf_sw = d;
      slices[n_slices].nchan = nc;
      slices[n_slices].chan_offset_in_bdf = (d < bhdr.num_spw) ? bdf_chan_offsets[d] : 0;
      slices[n_slices].start_hz = start_hz;
      slices[n_slices].step_hz = step_hz;
      slices[n_slices].ref_hz = sw->refFreq;
      slices[n_slices].baseband = sw->basebandName;
      slices[n_slices].is_zoom = is_zoom;
      n_slices++;
    }
    if (n_slices == 0 || pol_tbl == NULL) {
      bdf_reader_close(br);
      continue;
    }

    /* Group contiguous continuum slices into Miriad windows (unless nomerge) */
    MiriadWindow *wins = (MiriadWindow *)calloc((size_t)n_slices, sizeof(MiriadWindow));
    int nspect = 0;
    for (int i = 0; i < n_slices; i++) {
      SelectedSpwSlice *sl = &slices[i];
      bool merged = false;
      if (!nomerge && !sl->is_zoom) {
        /* Try to append to the most recent non-zoom window in the same baseband */
        for (int w = nspect - 1; w >= 0; w--) {
          if (!wins[w].is_zoom && wins[w].baseband == sl->baseband &&
              fabs(wins[w].step_hz - sl->step_hz) < 1.0) {
            double expected_next = wins[w].start_hz + (double)wins[w].total_chan * wins[w].step_hz;
            if (fabs(sl->start_hz - expected_next) < fabs(sl->step_hz) * 0.5 + 1.0) {
              wins[w].slice_idx[wins[w].n_slices++] = i;
              wins[w].total_chan += sl->nchan;
              merged = true;
              break;
            }
          }
        }
      }
      if (!merged) {
        MiriadWindow *nw = &wins[nspect++];
        nw->n_slices = 1;
        nw->slice_idx[0] = i;
        nw->total_chan = sl->nchan;
        nw->start_hz = sl->start_hz;
        nw->step_hz = sl->step_hz;
        nw->ref_hz = sl->ref_hz;
        nw->baseband = sl->baseband;
        nw->is_zoom = sl->is_zoom;
      }
    }

    if (nspect > MAXWIN) {
      fprintf(stderr,
              "asdmlod: warning: %d spectral windows exceeds Miriad MAXWIN=%d; "
              "truncating to %d (use ifsel= or options=nozoom to select a subset).\n",
              nspect, MAXWIN, MAXWIN);
      nspect = MAXWIN;
    }

    int ischan[MAXWIN], nschan[MAXWIN];
    double sfreq[MAXWIN], sdf[MAXWIN], restfreq[MAXWIN];
    int total_chan = 0;
    for (int w = 0; w < nspect; w++) {
      ischan[w] = total_chan + 1;
      nschan[w] = wins[w].total_chan;
      sfreq[w] = wins[w].start_hz * 1e-9;
      sdf[w] = wins[w].step_hz * 1e-9;
      restfreq[w] = wins[w].ref_hz * 1e-9;
      total_chan += wins[w].total_chan;
    }

    uvputvri_c(tno, "nspect", &nspect, 1);
    uvputvri_c(tno, "ischan", ischan, nspect);
    uvputvri_c(tno, "nschan", nschan, nspect);
    uvputvrd_c(tno, "sfreq", sfreq, nspect);
    uvputvrd_c(tno, "sdf", sdf, nspect);
    uvputvrd_c(tno, "restfreq", restfreq, nspect);

    /* Scan intent -> sctype */
    ScanTable *scn = find_scan(ds, mrow->scanNumber);
    if (scn != NULL && scn->numIntent > 0 && scn->scanIntent != NULL) {
      put_uv_str(tno, "sctype", scan_intent_string(scn->scanIntent[0]));
    } else {
      put_uv_str(tno, "sctype", "UNSPECIFIED");
    }

    /* Field & Source coordinates */
    FieldTable *fld = find_field(ds, mrow->fieldId.id);
    SourceTable *src = (fld != NULL) ? find_source(ds, fld->sourceId) : NULL;
    const char *src_name = (src && src->sourceName[0]) ? src->sourceName
                           : (fld && fld->fieldName[0] ? fld->fieldName : "UNKNOWN");
    const char *calcode = (src && src->code[0]) ? src->code
                          : (fld && fld->code[0] ? fld->code : "");
    double ra_rad = 0.0, dec_rad = 0.0;
    if (fld && fld->phaseDir && fld->phaseDir[0]) {
      ra_rad = fld->phaseDir[0][0];
      dec_rad = fld->phaseDir[0][1];
    } else if (src) {
      ra_rad = src->direction[0];
      dec_rad = src->direction[1];
    }
    put_uv_str(tno, "source", src_name);
    put_uv_str(tno, "calcode", calcode);
    uvputvrd_c(tno, "ra", &ra_rad, 1);
    uvputvrd_c(tno, "dec", &dec_rad, 1);
    uvputvrd_c(tno, "pntra", &ra_rad, 1);
    uvputvrd_c(tno, "pntdec", &dec_rad, 1);

    int npol = pol_tbl->numCorr;
    if (npol > MAX_POL) npol = MAX_POL;
    int n_bl = (cd_nant * (cd_nant - 1)) / 2;
    bool flg_ant_axis = flags_use_ant_axis(bhdr.axes_flags, bhdr.num_axes_flags);
    int n_flg_bal = flg_ant_axis ? cd_nant : n_bl;

    float *vis_buf = (float *)malloc((size_t)(2 * total_chan) * sizeof(float));
    int *flg_buf = (int *)malloc((size_t)total_chan * sizeof(int));

    BdfIntegration integ;
    while (bdf_reader_next_integration(br, &integ, &err)) {
      double mjd = (double)integ.mid_time / 86400.0e9;
      double jd = mjd + 2400000.5;
      float inttime = (float)((double)integ.interval_ns * 1e-9);

      /* Apparent coordinates & GAST/LST via SOFA */
      double obsra = ra_rad, obsdec = dec_rad, eo = 0.0;
      iauAtci13(ra_rad, dec_rad, 0.0, 0.0, 0.0, 0.0, 2400000.5, mjd,
                &obsra, &obsdec, &eo);
      double gast = iauGmst06(2400000.5, mjd, 2400000.5, mjd) +
                    iauEe06a(2400000.5, mjd);
      double lst = fmod(gast + lon_d, 2.0 * M_PI);
      if (lst < 0.0) lst += 2.0 * M_PI;
      double local_ha = lst - obsra;
      float chi_f = (float)atan2(sin(local_ha),
                                 tan(lat_d) * cos(obsdec) - sin(obsdec) * cos(local_ha));
      double el_rad = asin(sin(lat_d) * sin(obsdec) +
                           cos(lat_d) * cos(obsdec) * cos(local_ha));
      double az_rad = atan2(-cos(obsdec) * sin(local_ha),
                            cos(lat_d) * sin(obsdec) -
                            sin(lat_d) * cos(obsdec) * cos(local_ha));
      double antaz_deg = az_rad * 180.0 / M_PI;
      double antel_deg = el_rad * 180.0 / M_PI;
      float veldop_int_f = (float)compute_veldop(!bary, jd, obsra, obsdec,
                                                 ra_rad, dec_rad, lst, lat_d);

      uvputvrd_c(tno, "obsra", &obsra, 1);
      uvputvrd_c(tno, "obsdec", &obsdec, 1);
      uvputvrd_c(tno, "lst", &lst, 1);
      uvputvrr_c(tno, "inttime", &inttime, 1);
      uvputvrr_c(tno, "chi", &chi_f, 1);
      uvputvrd_c(tno, "antaz", &antaz_deg, 1);
      uvputvrd_c(tno, "antel", &antel_deg, 1);
      uvputvrr_c(tno, "veldop", &veldop_int_f, 1);

      /* Weather if available */
      for (WeatherTable *w = ds->asdm.weather_table_head; w != NULL; w = w->next) {
        if (integ.mid_time >= w->timeInterval.start &&
            integ.mid_time <= w->timeInterval.start + (ArrayTime)w->timeInterval.duration) {
          float airtemp = (float)(w->temperature - 273.15);
          float pressmb = (float)(w->pressure / 100.0);
          float relhumid = (float)w->relHumidity;
          float wind = (float)w->windSpeed;
          float winddir = (float)w->windDirection;
          uvputvrr_c(tno, "airtemp", &airtemp, 1);
          uvputvrr_c(tno, "pressmb", &pressmb, 1);
          uvputvrr_c(tno, "relhumid", &relhumid, 1);
          uvputvrr_c(tno, "wind", &wind, 1);
          uvputvrr_c(tno, "winddir", &winddir, 1);
          break;
        }
      }

      /* SysCal Tsys if available and not disabled; otherwise fall back to nominal 30 K */
      if (!notsys) {
        float tsys_arr[MAX_ANT * MAXWIN];
        float xtsys_arr[MAX_ANT * MAXWIN];
        float ytsys_arr[MAX_ANT * MAXWIN];
        for (int w = 0; w < nspect; w++) {
          for (int a = 0; a < cd_nant; a++) {
            float tx = 30.0f, ty = 30.0f;
            for (SysCal *sc = ds->asdm.syscal_table_head; sc != NULL; sc = sc->next) {
              if (sc->antennaId.id == cd->antennaId[a].id && sc->tsysFlag && sc->tsysSpectrum) {
                tx = (float)sc->tsysSpectrum[0][0];
                ty = (sc->numReceptor > 1) ? (float)sc->tsysSpectrum[1][0] : tx;
                break;
              }
            }
            xtsys_arr[w * cd_nant + a] = tx;
            ytsys_arr[w * cd_nant + a] = ty;
            tsys_arr[w * cd_nant + a] = sqrtf(fmaxf(tx * ty, 0.0f));
          }
        }
        uvputvrr_c(tno, "xtsys", xtsys_arr, nspect * cd_nant);
        uvputvrr_c(tno, "ytsys", ytsys_arr, nspect * cd_nant);
        uvputvrr_c(tno, "systemp", tsys_arr, nspect * cd_nant);
      }

      /* Cross-correlations: loop i1 = 0..cd_nant-1, i2 = i1+1..cd_nant-1 */
      double ha = gast - obsra;
      double sha = sin(ha), cha = cos(ha);
      double sdec = sin(obsdec), cdec = cos(obsdec);
      double ns_per_m = 1e9 / C_M_S;

      for (int i1 = 0; i1 < cd_nant; i1++) {
        for (int i2 = i1 + 1; i2 < cd_nant; i2++) {
          /* ALMA BDF / atasdm baseline_index() uses (i2 * (i2 - 1)) / 2 + i1 */
          int bl = (i2 * (i2 - 1)) / 2 + i1;
          int a1 = cd_ant_idx[i1];
          int a2 = cd_ant_idx[i2];
          double bx = ant_xyz[a1][0] - ant_xyz[a2][0];
          double by = ant_xyz[a1][1] - ant_xyz[a2][1];
          double bz = ant_xyz[a1][2] - ant_xyz[a2][2];

          double preamble[5];
          preamble[0] = ns_per_m * (bx * sha + by * cha);
          preamble[1] = ns_per_m * (-bx * sdec * cha + by * sdec * sha + bz * cdec);
          preamble[2] = ns_per_m * (bx * cdec * cha - by * cdec * sha + bz * sdec);
          preamble[3] = jd;
          preamble[4] = (double)(256 * cd_miriad_ant[i1] + cd_miriad_ant[i2]);

          uvputvri_c(tno, "npol", &npol, 1);
          for (int p = 0; p < npol; p++) {
            int polcode = stokes_to_miriad_pol(pol_tbl->corrType[p]);
            uvputvri_c(tno, "pol", &polcode, 1);

            int out_ch = 0;
            for (int w = 0; w < nspect; w++) {
              for (int si = 0; si < wins[w].n_slices; si++) {
                SelectedSpwSlice *sl = &slices[wins[w].slice_idx[si]];
                for (int ch = 0; ch < sl->nchan; ch++, out_ch++) {
                  int flat_ch = sl->chan_offset_in_bdf + ch;
                  size_t eidx = bdf_flat_index(
                      bhdr.axes_cross, bhdr.num_axes_cross,
                      n_bl, total_bdf_chan, npol,
                      bl, flat_ch, p, true);
                  if (integ.cross_data && (2 * eidx + 1) < integ.cross_num_floats) {
                    vis_buf[2 * out_ch]     = integ.cross_data[2 * eidx];
                    vis_buf[2 * out_ch + 1] = integ.cross_data[2 * eidx + 1];
                  } else {
                    vis_buf[2 * out_ch] = 0.0f;
                    vis_buf[2 * out_ch + 1] = 0.0f;
                  }
                  int good = 1;
                  if (integ.flags && !flg_ant_axis) {
                    size_t fidx = bdf_flat_index(
                        bhdr.axes_flags, bhdr.num_axes_flags,
                        n_flg_bal, total_bdf_chan, npol,
                        bl, flat_ch, p, false);
                    if (fidx < integ.flags_num && integ.flags[fidx] != 0) {
                      good = 0;
                    }
                  }
                  /* Guard against NaN/Inf visibilities */
                  if (!isfinite(vis_buf[2 * out_ch]) || !isfinite(vis_buf[2 * out_ch + 1])) {
                    vis_buf[2 * out_ch] = 0.0f;
                    vis_buf[2 * out_ch + 1] = 0.0f;
                    good = 0;
                  }
                  flg_buf[out_ch] = good;
                }
              }
            }
            uvwrite_c(tno, preamble, vis_buf, flg_buf, total_chan);
            total_records++;
          }
        }
      }

      /* Autocorrelations if enabled and autoData present */
      if (!noauto && integ.auto_data != NULL && integ.auto_num_floats > 0) {
        int auto_npol = (bhdr.num_spw > 0 && bhdr.spws[0].num_sd_pol > 0)
                            ? bhdr.spws[0].num_sd_pol : 2;
        if (auto_npol > npol) auto_npol = npol;
        for (int a = 0; a < cd_nant; a++) {
          double preamble[5] = {
              0.0, 0.0, 0.0, jd, (double)(256 * cd_miriad_ant[a] + cd_miriad_ant[a])};
          uvputvri_c(tno, "npol", &auto_npol, 1);
          for (int p = 0; p < auto_npol; p++) {
            int polcode = stokes_to_miriad_pol(pol_tbl->corrType[p]);
            uvputvri_c(tno, "pol", &polcode, 1);
            int out_ch = 0;
            for (int w = 0; w < nspect; w++) {
              for (int si = 0; si < wins[w].n_slices; si++) {
                SelectedSpwSlice *sl = &slices[wins[w].slice_idx[si]];
                for (int ch = 0; ch < sl->nchan; ch++, out_ch++) {
                  int flat_ch = sl->chan_offset_in_bdf + ch;
                  size_t eidx = bdf_flat_index(
                      bhdr.axes_auto, bhdr.num_axes_auto,
                      cd_nant, total_bdf_chan, auto_npol,
                      a, flat_ch, p, true);
                  if (eidx < integ.auto_num_floats && isfinite(integ.auto_data[eidx])) {
                    vis_buf[2 * out_ch] = integ.auto_data[eidx];
                    vis_buf[2 * out_ch + 1] = 0.0f;
                    flg_buf[out_ch] = 1;
                  } else {
                    vis_buf[2 * out_ch] = 0.0f;
                    vis_buf[2 * out_ch + 1] = 0.0f;
                    flg_buf[out_ch] = 0;
                  }
                }
              }
            }
            uvwrite_c(tno, preamble, vis_buf, flg_buf, total_chan);
            total_records++;
          }
        }
      }

      bdf_integration_free(&integ);
    }

    free(wins);
    free(vis_buf);
    free(flg_buf);
    bdf_reader_close(br);
  }

    dataset_close(ds_fd, &err);
  } /* end for in_idx */

  for (int i = 0; i < n_inputs; i++) {
    free(in_paths[i]);
  }

  hisopen_c(tno, "write");
  hiswrite_c(tno, "ASDMLOD: Miriad ASDM loader for BIGCAT/ATCA");
  hisclose_c(tno);
  uvclose_c(tno);

  printf("asdmlod: wrote %d visibility records to %s\n", total_records, out_path);
  return 0;
}
