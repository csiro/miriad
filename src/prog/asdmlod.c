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
  snprintf(buf, sizeof(buf), "%.31s",
           (val != NULL && val[0] != '\0') ? val : " ");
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

static bool axes_has_axis(const AxisName *axes, int n_axes, AxisName target) {
  for (int a = 0; a < n_axes; a++) {
    if (axes[a] == target) return true;
  }
  return false;
}

static bool axes_has_pol(const AxisName *axes, int n_axes) {
  return axes_has_axis(axes, n_axes, AXISNAME_POL) ||
         axes_has_axis(axes, n_axes, AXISNAME_STO);
}

/* Compute flat element index in BDF crossData / autoData / flags.
 * Handles variable-length SPWs by treating (SPW, SPP) as a single flat
 * channel axis of length total_bdf_chan at position flat_chan = spw_offset[spw] + ch
 * when SPP is present, or (num_spw, spw_idx) when SPW appears without SPP.
 * Also collapses combined "BAL ANT" (parsed as BAL followed by ANT) into one axis.
 */
static size_t bdf_flat_index(const AxisName *axes, int n_axes,
                             int n_bal_or_ant, int num_spw, int total_bdf_chan,
                             int n_pol, int bal_ant_idx, int spw_idx,
                             int flat_chan, int pol_idx) {
  size_t idx = 0;
  bool seen_bal_or_ant = false;
  bool seen_spw_or_spp = false;
  bool has_spp = axes_has_axis(axes, n_axes, AXISNAME_SPP);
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
        if (seen_bal_or_ant) {
          continue;
        }
        seen_bal_or_ant = true;
        len = n_bal_or_ant;
        pos = bal_ant_idx;
        break;
      case AXISNAME_SPW:
      case AXISNAME_SPP:
        if (seen_spw_or_spp) {
          continue;
        }
        seen_spw_or_spp = true;
        if (has_spp) {
          len = total_bdf_chan;
          pos = flat_chan;
        } else {
          len = (num_spw > 0) ? num_spw : 1;
          pos = spw_idx;
        }
        break;
      case AXISNAME_POL:
      case AXISNAME_STO:
        len = (n_pol > 0) ? n_pol : 1;
        pos = (pol_idx < len) ? pol_idx : 0;
        break;
      default:
        len = 1; pos = 0;
        break;
    }
    idx = idx * (size_t)len + (size_t)pos;
  }
  return idx;
}

static void stokes_receptors(StokesParameter s, int *r1, int *r2) {
  switch (s) {
    case STOKESPARAMETER_YY:
    case STOKESPARAMETER_LL:
      *r1 = 1; *r2 = 1;
      break;
    case STOKESPARAMETER_XY:
    case STOKESPARAMETER_RL:
      *r1 = 0; *r2 = 1;
      break;
    case STOKESPARAMETER_YX:
    case STOKESPARAMETER_LR:
      *r1 = 1; *r2 = 0;
      break;
    default:
      *r1 = 0; *r2 = 0;
      break;
  }
}

static bool syscal_matches_time(const SysCal *sc, ArrayTime mid_time, int tier) {
  ArrayTime t0 = sc->timeInterval.start;
  Interval dur = sc->timeInterval.duration;
  if (tier == 0) {
    /* Primary match: covers atasdm [start, start + dur) and per-integ ALMA (mid, dur) */
    if (dur > 0) {
      return (mid_time >= t0) && (mid_time < t0 + (ArrayTime)dur);
    }
    return (t0 == 0 && dur == 0) || (mid_time == t0);
  }
  if (tier == 1) {
    /* ALMA multi-integration midpoint convention: [mid - dur/2, mid + dur/2] */
    if (dur > 0) {
      ArrayTime half = (ArrayTime)dur / 2;
      ArrayTime lo = (t0 > half) ? (t0 - half) : 0;
      ArrayTime hi = t0 + ((ArrayTime)dur - half);
      return (mid_time >= lo) && (mid_time <= hi);
    }
    return false;
  }
  /* Tier 2: closed [start, start + dur] fallback when no half-open/midpoint row matched */
  if (dur > 0) {
    return (mid_time >= t0) && (mid_time <= t0 + (ArrayTime)dur);
  }
  return false;
}

static bool find_syscal_tsys(DataSet *ds, int ant_id, int sw_id,
                             ArrayTime mid_time, float *tx_out, float *ty_out) {
  const SysCal *best = NULL;
  for (int tier = 0; tier < 3 && best == NULL; tier++) {
    for (const SysCal *sc = ds->asdm.syscal_table_head; sc != NULL; sc = sc->next) {
      if (sc->antennaId.id != ant_id || sc->spectralWindowId.id != sw_id) continue;
      if (!sc->tsysFlag || sc->tsysSpectrum == NULL || sc->numReceptor < 1) continue;
      if (!syscal_matches_time(sc, mid_time, tier)) continue;
      if (best == NULL ||
          (sc->timeInterval.duration > 0 &&
           (best->timeInterval.duration <= 0 ||
            sc->timeInterval.duration < best->timeInterval.duration))) {
        best = sc;
      }
    }
  }
  if (best == NULL) return false;

  int nch = (best->numChan > 0) ? best->numChan : 1;
  double sum_x = 0.0, sum_y = 0.0;
  int cnt_x = 0, cnt_y = 0;
  for (int c = 0; c < nch; c++) {
    double vx = best->tsysSpectrum[0][c];
    if (isfinite(vx) && vx > 0.0) {
      sum_x += vx;
      cnt_x++;
    }
    if (best->numReceptor > 1 && best->tsysSpectrum[1] != NULL) {
      double vy = best->tsysSpectrum[1][c];
      if (isfinite(vy) && vy > 0.0) {
        sum_y += vy;
        cnt_y++;
      }
    }
  }
  float tx = (cnt_x > 0) ? (float)(sum_x / cnt_x) : (float)best->tsysSpectrum[0][0];
  float ty = (best->numReceptor > 1 && best->tsysSpectrum[1] != NULL)
                 ? ((cnt_y > 0) ? (float)(sum_y / cnt_y) : (float)best->tsysSpectrum[1][0])
                 : tx;
  *tx_out = tx;
  *ty_out = ty;
  return true;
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

static void stokes_pol_types(StokesParameter s, PolarizationType *p1,
                             PolarizationType *p2) {
  switch (s) {
    case STOKESPARAMETER_XX: *p1 = POLARIZATIONTYPE_X; *p2 = POLARIZATIONTYPE_X; break;
    case STOKESPARAMETER_YY: *p1 = POLARIZATIONTYPE_Y; *p2 = POLARIZATIONTYPE_Y; break;
    case STOKESPARAMETER_XY: *p1 = POLARIZATIONTYPE_X; *p2 = POLARIZATIONTYPE_Y; break;
    case STOKESPARAMETER_YX: *p1 = POLARIZATIONTYPE_Y; *p2 = POLARIZATIONTYPE_X; break;
    case STOKESPARAMETER_RR: *p1 = POLARIZATIONTYPE_R; *p2 = POLARIZATIONTYPE_R; break;
    case STOKESPARAMETER_LL: *p1 = POLARIZATIONTYPE_L; *p2 = POLARIZATIONTYPE_L; break;
    case STOKESPARAMETER_RL: *p1 = POLARIZATIONTYPE_R; *p2 = POLARIZATIONTYPE_L; break;
    case STOKESPARAMETER_LR: *p1 = POLARIZATIONTYPE_L; *p2 = POLARIZATIONTYPE_R; break;
    default:                 *p1 = POLARIZATIONTYPE_BOTH; *p2 = POLARIZATIONTYPE_BOTH; break;
  }
}

static StokesParameter swap_cross_hand(StokesParameter s) {
  switch (s) {
    case STOKESPARAMETER_XY: return STOKESPARAMETER_YX;
    case STOKESPARAMETER_YX: return STOKESPARAMETER_XY;
    case STOKESPARAMETER_RL: return STOKESPARAMETER_LR;
    case STOKESPARAMETER_LR: return STOKESPARAMETER_RL;
    default:                 return s;
  }
}

static bool xml_flag_matches(const DataSet *ds, ArrayTime mid_time,
                             int ant1_id, int ant2_id, int sw_id, int chan,
                             StokesParameter st) {
  if (ds == NULL || ds->asdm.flag_table_head == NULL) return false;
  PolarizationType p1 = POLARIZATIONTYPE_BOTH, p2 = POLARIZATIONTYPE_BOTH;
  stokes_pol_types(st, &p1, &p2);

  for (const FlagTable *ft = ds->asdm.flag_table_head; ft != NULL; ft = ft->next) {
    if (ft->endTime > 0 && (mid_time < ft->startTime || mid_time > ft->endTime)) {
      continue;
    }
    bool has_ant = (ft->numAntenna > 0 && ft->antennaId != NULL);
    bool has_pair = (ft->numPairedAntenna > 0 && ft->pairedAntennaId != NULL);
    bool has_pol = (ft->numPolarizationType > 0 && ft->polarizationType != NULL);
    if (has_ant && !has_pair) {
      bool a1_listed = false, a2_listed = false;
      for (int i = 0; i < ft->numAntenna; i++) {
        if (ft->antennaId[i].id == ant1_id) a1_listed = true;
        if (ft->antennaId[i].id == ant2_id) a2_listed = true;
      }
      if (!a1_listed && !a2_listed) continue;
      if (has_pol) {
        bool p1_hit = false, p2_hit = false;
        for (int i = 0; i < ft->numPolarizationType; i++) {
          PolarizationType fp = ft->polarizationType[i];
          if (fp == POLARIZATIONTYPE_BOTH || fp == p1 || p1 == POLARIZATIONTYPE_BOTH) {
            p1_hit = true;
          }
          if (fp == POLARIZATIONTYPE_BOTH || fp == p2 || p2 == POLARIZATIONTYPE_BOTH) {
            p2_hit = true;
          }
        }
        if (!((a1_listed && p1_hit) || (a2_listed && p2_hit))) continue;
      }
    } else {
      if (has_ant) {
        bool ant_hit = false;
        for (int i = 0; i < ft->numAntenna && !ant_hit; i++) {
          int aid = ft->antennaId[i].id;
          for (int j = 0; j < ft->numPairedAntenna; j++) {
            int pid = ft->pairedAntennaId[j].id;
            if ((aid == ant1_id && pid == ant2_id) ||
                (aid == ant2_id && pid == ant1_id)) {
              ant_hit = true;
              break;
            }
          }
        }
        if (!ant_hit) continue;
      }
      if (has_pol) {
        bool pol_hit = false;
        for (int i = 0; i < ft->numPolarizationType; i++) {
          PolarizationType fp = ft->polarizationType[i];
          if (fp == POLARIZATIONTYPE_BOTH || fp == p1 || fp == p2 ||
              p1 == POLARIZATIONTYPE_BOTH) {
            pol_hit = true;
            break;
          }
        }
        if (!pol_hit) continue;
      }
    }
    if (ft->numSpectralWindow > 0 && ft->spectralWindowId != NULL) {
      bool sw_hit = false;
      for (int i = 0; i < ft->numSpectralWindow; i++) {
        if (ft->spectralWindowId[i].id == sw_id) {
          sw_hit = true;
          break;
        }
      }
      if (!sw_hit) continue;
    }
    if (ft->numChan > 0 && ft->channel != NULL) {
      bool ch_hit = false;
      for (int i = 0; i < ft->numChan; i++) {
        if (ft->channel[i] != NULL &&
            ft->channel[i][0] == sw_id &&
            chan >= ft->channel[i][1] &&
            chan <= ft->channel[i][2]) {
          ch_hit = true;
          break;
        }
      }
      if (!ch_hit) continue;
    }
    return true;
  }
  return false;
}

typedef struct {
  int bdf_sw;
  int sw_id;
  int nchan;
  int chan_offset_in_bdf;
  double start_hz;
  double step_hz;
  double ref_hz;
  double scale_factor;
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
  char tok_buf[256] = "";

  bool noauto = false;
  bool notsys = false;
  bool nozoom = false;
  bool nomerge = false;
  bool bary = false;

  bool sel_mask[MAX_BDF_SPW + 1];
  memset(sel_mask, 0, sizeof(sel_mask));
  bool has_sel = false;

  keyini_c(argc, argv);
  while (n_inputs < MAX_INPUTS) {
    keyf_c("in", in_buf, "");
    if (in_buf[0] == '\0') break;
    in_paths[n_inputs++] = strdup(in_buf);
  }
  keya_c("out", out_path, "");

  while (true) {
    keya_c("ifsel", tok_buf, "");
    if (tok_buf[0] == '\0') break;
    has_sel = true;
    char *save = NULL;
    for (char *sub = strtok_r(tok_buf, ", ", &save); sub != NULL;
         sub = strtok_r(NULL, ", ", &save)) {
      char *dash = strchr(sub, '-');
      if (dash != NULL && dash != sub) {
        char *end1 = NULL, *end2 = NULL;
        long lo = strtol(sub, &end1, 10);
        long hi = strtol(dash + 1, &end2, 10);
        if (end1 != dash || *end2 != '\0' || lo < 1 || hi < lo || hi > MAX_BDF_SPW) {
          char msg[256];
          snprintf(msg, sizeof(msg), "Invalid ifsel range '%s'.", sub);
          bug_c('f', msg);
        }
        for (long v = lo; v <= hi; v++) sel_mask[v] = true;
      } else {
        char *endp = NULL;
        long v = strtol(sub, &endp, 10);
        if (*endp != '\0' || v < 1 || v > MAX_BDF_SPW) {
          char msg[256];
          snprintf(msg, sizeof(msg), "Invalid ifsel value '%s'.", sub);
          bug_c('f', msg);
        }
        sel_mask[v] = true;
      }
    }
  }

  static const char *const valid_opts[] = {
      "noauto", "notsys", "nozoom", "nomerge", "bary"};
  bool *const opt_flags[] = {&noauto, &notsys, &nozoom, &nomerge, &bary};
  const int n_valid_opts = (int)(sizeof(valid_opts) / sizeof(valid_opts[0]));

  while (true) {
    keya_c("options", tok_buf, "");
    if (tok_buf[0] == '\0') break;
    char *save = NULL;
    for (char *sub = strtok_r(tok_buf, ", ", &save); sub != NULL;
         sub = strtok_r(NULL, ", ", &save)) {
      size_t olen = strlen(sub);
      for (size_t k = 0; k < olen; k++) {
        sub[k] = (char)tolower((unsigned char)sub[k]);
      }
      int matched = -1;
      for (int k = 0; k < n_valid_opts; k++) {
        if (strncmp(sub, valid_opts[k], olen) == 0) {
          if (matched >= 0) {
            char msg[256];
            snprintf(msg, sizeof(msg), "Ambiguous option '%s'.", sub);
            bug_c('f', msg);
          }
          matched = k;
        }
      }
      if (matched < 0) {
        char msg[256];
        snprintf(msg, sizeof(msg), "Unrecognised option '%s'.", sub);
        bug_c('f', msg);
      }
      *opt_flags[matched] = true;
    }
  }
  keyfin_c();

  if (n_inputs == 0 || out_path[0] == '\0') {
    bug_c('f', "Both 'in' and 'out' parameters must be specified.");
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
      char errmsg[2048];
      snprintf(errmsg, sizeof(errmsg), "Failed to open ASDM dataset '%s'.",
               in_paths[in_idx]);
      bug_c('f', errmsg);
    }
    DataSet *ds = dataset_get(ds_fd, &err);
    if (ds == NULL) {
      char errmsg[2048];
      snprintf(errmsg, sizeof(errmsg),
               "Failed to access ASDM dataset structure for '%s'.",
               in_paths[in_idx]);
      bug_c('f', errmsg);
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
    if (cd == NULL) {
      char errmsg[2048];
      snprintf(errmsg, sizeof(errmsg),
               "Missing ConfigDescription_%d referenced in ASDM dataset '%s' (BDF '%s').",
               mrow->configDescriptionId.id, in_paths[in_idx],
               mrow->dataUID.entity_uid);
      bug_c('f', errmsg);
    }

    /* Map ConfigDescription antennas to our ant_xyz indices and Miriad antenna numbers */
    int cd_nant = cd->numAntenna;
    if (cd_nant < 0 || cd_nant > MAX_ANT) {
      char errmsg[2048];
      snprintf(errmsg, sizeof(errmsg),
               "ConfigDescription_%d in ASDM dataset '%s' (BDF '%s') has %d antennas "
               "(maximum supported is %d).",
               mrow->configDescriptionId.id, in_paths[in_idx],
               mrow->dataUID.entity_uid, cd_nant, MAX_ANT);
      bug_c('f', errmsg);
    }
    int cd_ant_idx[MAX_ANT];
    int cd_miriad_ant[MAX_ANT];
    for (int i = 0; i < cd_nant; i++) {
      bool found = false;
      for (int j = 0; j < n_ant_rows; j++) {
        if (ant_ids[j] == cd->antennaId[i].id) {
          cd_ant_idx[i] = j;
          cd_miriad_ant[i] = ant_miriad_num[j];
          found = true;
          break;
        }
      }
      if (!found) {
        char errmsg[2048];
        snprintf(errmsg, sizeof(errmsg),
                 "Missing Antenna_%d referenced by ConfigDescription_%d in ASDM dataset '%s' "
                 "(BDF '%s').",
                 cd->antennaId[i].id, mrow->configDescriptionId.id,
                 in_paths[in_idx], mrow->dataUID.entity_uid);
        bug_c('f', errmsg);
      }
    }

    /* Open BDF file first so we know exact per-SPW channel counts & offsets */
    BdfHeader bhdr;
    BdfReader *br = bdf_reader_open(ds, mrow->dataUID.entity_uid, &bhdr, &err);
    if (br == NULL) {
      char errmsg[2048];
      snprintf(errmsg, sizeof(errmsg),
               "Failed to open BDF '%s' in ASDM dataset '%s'.",
               mrow->dataUID.entity_uid, in_paths[in_idx]);
      bug_c('f', errmsg);
    }

    int bdf_chan_offsets[MAX_BDF_SPW];
    int total_bdf_chan = 0;
    int ref_cross_npol = -1;
    for (int s = 0; s < bhdr.num_spw && s < MAX_BDF_SPW; s++) {
      bdf_chan_offsets[s] = total_bdf_chan;
      total_bdf_chan += (int)bhdr.spws[s].num_spectral_point;
      if (bhdr.correlation_mode != CORRELATIONMODE_AUTO_ONLY &&
          bhdr.spws[s].num_cross_pol > 0) {
        if (ref_cross_npol < 0) {
          ref_cross_npol = bhdr.spws[s].num_cross_pol;
        } else if (bhdr.spws[s].num_cross_pol != ref_cross_npol) {
          char errmsg[2048];
          snprintf(errmsg, sizeof(errmsg),
                   "Heterogeneous cross-polarization product counts across spectral windows "
                   "(%d vs %d at BDF window %d) in BDF '%s' of ASDM dataset '%s' are not supported.",
                   ref_cross_npol, bhdr.spws[s].num_cross_pol, s + 1,
                   mrow->dataUID.entity_uid, in_paths[in_idx]);
          bug_c('f', errmsg);
        }
      }
    }

    /* Deduplicate DataDescription entries by spectralWindowId: BIGCAT/atasdm
     * writes separate cross-pol and auto-pol DataDescription rows for the same
     * spectral window. Preserve first-seen order and prefer the entry with more
     * polarization products (typically cross-pol). */
    struct {
      DataDescriptionTable *dd;
      SpectralWindowTable *sw;
      PolarizationTable *pol;
    } unique_sw[MAX_BDF_SPW];
    int n_unique_sw = 0;

    for (int dd_i = 0; dd_i < cd->numDataDescription; dd_i++) {
      DataDescriptionTable *dd = find_datadesc(ds, cd->dataDescriptionId[dd_i].id);
      if (dd == NULL) {
        char errmsg[2048];
        snprintf(errmsg, sizeof(errmsg),
                 "Missing DataDescription_%d referenced in ASDM dataset '%s' (BDF '%s').",
                 cd->dataDescriptionId[dd_i].id, in_paths[in_idx],
                 mrow->dataUID.entity_uid);
        bug_c('f', errmsg);
      }
      if (dd->dataDescriptionType != DATADESCRIPTION_TYPE_POLARIZATION) continue;
      SpectralWindowTable *sw = find_spw(ds, dd->spectralWindowId.id);
      if (sw == NULL) {
        char errmsg[2048];
        snprintf(errmsg, sizeof(errmsg),
                 "Missing SpectralWindow_%d referenced in ASDM dataset '%s' (BDF '%s').",
                 dd->spectralWindowId.id, in_paths[in_idx],
                 mrow->dataUID.entity_uid);
        bug_c('f', errmsg);
      }
      PolarizationTable *dd_pol = find_pol(ds, dd->polarizationId.id);
      if (dd_pol == NULL) {
        char errmsg[2048];
        snprintf(errmsg, sizeof(errmsg),
                 "Missing Polarization_%d referenced in ASDM dataset '%s' (BDF '%s').",
                 dd->polarizationId.id, in_paths[in_idx],
                 mrow->dataUID.entity_uid);
        bug_c('f', errmsg);
      }

      int existing = -1;
      for (int u = 0; u < n_unique_sw; u++) {
        if (unique_sw[u].sw->spectralWindowId.id == sw->spectralWindowId.id) {
          existing = u;
          break;
        }
      }
      if (existing >= 0) {
        if (dd_pol->numCorr > unique_sw[existing].pol->numCorr) {
          unique_sw[existing].dd = dd;
          unique_sw[existing].sw = sw;
          unique_sw[existing].pol = dd_pol;
        }
      } else if (n_unique_sw < MAX_BDF_SPW) {
        unique_sw[n_unique_sw].dd = dd;
        unique_sw[n_unique_sw].sw = sw;
        unique_sw[n_unique_sw].pol = dd_pol;
        n_unique_sw++;
      }
    }

    /* Collect selected SPW slices */
    SelectedSpwSlice slices[MAX_BDF_SPW];
    int n_slices = 0;
    PolarizationTable *pol_tbl = NULL;

    for (int d = 0; d < n_unique_sw && n_slices < MAX_BDF_SPW; d++) {
      SpectralWindowTable *sw = unique_sw[d].sw;
      PolarizationTable *dd_pol = unique_sw[d].pol;

      bool is_zoom = (strstr(sw->name, "zoom") != NULL || strstr(sw->name, "ZOOM") != NULL);
      if (nozoom && is_zoom) continue;
      if (!spw_selected(d + 1, sel_mask, has_sel)) continue;

      if (pol_tbl == NULL) {
        pol_tbl = dd_pol;
      } else if (pol_tbl->polarizationId.id != dd_pol->polarizationId.id) {
        bool same_pol = (pol_tbl->numCorr == dd_pol->numCorr);
        for (int pk = 0; same_pol && pk < pol_tbl->numCorr; pk++) {
          if (pol_tbl->corrType[pk] != dd_pol->corrType[pk]) same_pol = false;
        }
        if (!same_pol) {
          char errmsg[2048];
          snprintf(errmsg, sizeof(errmsg),
                   "Selected spectral window %d (Polarization_%d) has different polarizations "
                   "than earlier selected window (Polarization_%d) in ASDM dataset '%s'.",
                   d + 1, dd_pol->polarizationId.id, pol_tbl->polarizationId.id,
                   in_paths[in_idx]);
          bug_c('f', errmsg);
        }
      }

      int nc = (int)sw->numChan;
      double step_hz = sw->chanFreqStep;
      if (step_hz == 0.0 && sw->chanFreqArray != NULL && sw->numChan > 1) {
        step_hz = sw->chanFreqArray[1] - sw->chanFreqArray[0];
      }
      if (step_hz == 0.0) {
        step_hz = sw->chanWidth;
      }
      if (step_hz == 0.0 && sw->chanWidthArray != NULL) {
        step_hz = sw->chanWidthArray[0];
      }
      if (step_hz == 0.0 && sw->numChan > 0) {
        step_hz = sw->totBandwidth / (double)sw->numChan;
      }
      double start_hz = (sw->chanFreqArray != NULL) ? sw->chanFreqArray[0] : sw->chanFreqStart;
      if (start_hz == 0.0) start_hz = sw->refFreq;

      if (d >= bhdr.num_spw || d >= MAX_BDF_SPW) {
        char errmsg[2048];
        snprintf(errmsg, sizeof(errmsg),
                 "Selected spectral window %d (SpectralWindow_%d) has no matching window "
                 "in BDF '%s' of ASDM dataset '%s' (BDF has %d spectral window(s)).",
                 d + 1, sw->spectralWindowId.id, mrow->dataUID.entity_uid,
                 in_paths[in_idx], bhdr.num_spw);
        bug_c('f', errmsg);
      }
      if (bhdr.spws[d].num_spectral_point != (unsigned long)nc) {
        char errmsg[2048];
        snprintf(errmsg, sizeof(errmsg),
                 "Selected spectral window %d (SpectralWindow_%d) has %d channels in XML "
                 "but %lu channels in BDF '%s' of ASDM dataset '%s'.",
                 d + 1, sw->spectralWindowId.id, nc,
                 bhdr.spws[d].num_spectral_point, mrow->dataUID.entity_uid,
                 in_paths[in_idx]);
        bug_c('f', errmsg);
      }

      slices[n_slices].bdf_sw = d;
      slices[n_slices].sw_id = sw->spectralWindowId.id;
      slices[n_slices].nchan = nc;
      slices[n_slices].chan_offset_in_bdf = bdf_chan_offsets[d];
      slices[n_slices].start_hz = start_hz;
      slices[n_slices].step_hz = step_hz;
      slices[n_slices].ref_hz = sw->refFreq;
      slices[n_slices].scale_factor = bhdr.spws[d].scale_factor;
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
    if (fld == NULL) {
      char errmsg[2048];
      snprintf(errmsg, sizeof(errmsg),
               "Missing Field_%d referenced in ASDM dataset '%s' (BDF '%s').",
               mrow->fieldId.id, in_paths[in_idx],
               mrow->dataUID.entity_uid);
      bug_c('f', errmsg);
    }
    SourceTable *src = (fld->sourceId >= 0) ? find_source(ds, fld->sourceId) : NULL;
    const char *src_name = (src && src->sourceName[0]) ? src->sourceName
                           : (fld->fieldName[0] ? fld->fieldName : "UNKNOWN");
    const char *calcode = (src && src->code[0]) ? src->code
                          : (fld->code[0] ? fld->code : "");
    double ra_rad = 0.0, dec_rad = 0.0;
    if (fld->phaseDir && fld->phaseDir[0]) {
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
    int bdf_num_spw = (bhdr.num_spw > 0) ? bhdr.num_spw : n_unique_sw;

    bool flg_has_bal = axes_has_axis(bhdr.axes_flags, bhdr.num_axes_flags, AXISNAME_BAL) ||
                       axes_has_axis(bhdr.axes_flags, bhdr.num_axes_flags, AXISNAME_BALANT);
    bool flg_has_ant = axes_has_axis(bhdr.axes_flags, bhdr.num_axes_flags, AXISNAME_ANT) ||
                       axes_has_axis(bhdr.axes_flags, bhdr.num_axes_flags, AXISNAME_BALANT);
    bool flg_has_pol = axes_has_pol(bhdr.axes_flags, bhdr.num_axes_flags);
    bool flg_has_spp = axes_has_axis(bhdr.axes_flags, bhdr.num_axes_flags, AXISNAME_SPP);
    int flg_freq_slots = flg_has_spp ? total_bdf_chan : (bdf_num_spw > 0 ? bdf_num_spw : 1);

    int auto_npol_hdr = (bhdr.num_spw > 0 && bhdr.spws[0].num_sd_pol > 0)
                            ? bhdr.spws[0].num_sd_pol : 2;
    if (auto_npol_hdr > npol) auto_npol_hdr = npol;

    int flg_cross_npol = flg_has_pol ? npol : 1;
    int flg_ant_npol = flg_has_pol ? auto_npol_hdr : 1;
    if (flg_has_pol && flg_freq_slots > 0 && bhdr.flags_size > 0) {
      if (flg_has_bal && !flg_has_ant && n_bl > 0) {
        size_t base = (size_t)n_bl * (size_t)flg_freq_slots;
        if (bhdr.flags_size % base == 0) {
          flg_cross_npol = (int)(bhdr.flags_size / base);
        }
      } else if (flg_has_ant && !flg_has_bal && cd_nant > 0) {
        size_t base = (size_t)cd_nant * (size_t)flg_freq_slots;
        if (bhdr.flags_size % base == 0) {
          flg_ant_npol = (int)(bhdr.flags_size / base);
        }
      } else if (flg_has_bal && flg_has_ant && (n_bl + cd_nant) > 0) {
        size_t uniform_base = (size_t)(n_bl + cd_nant) * (size_t)flg_freq_slots;
        if (bhdr.flags_size == uniform_base * (size_t)npol) {
          flg_ant_npol = npol;
        }
      }
    }

    float *vis_buf = (float *)malloc((size_t)(2 * total_chan) * sizeof(float));
    int *flg_buf = (int *)malloc((size_t)total_chan * sizeof(int));

    BdfIntegration integ;
    int n_integ = 0;
    asdm_init_error(&err);
    while (bdf_reader_next_integration(br, &integ, &err)) {
      n_integ++;
      double mjd = (double)integ.mid_time / 86400.0e9;
      double jd = mjd + 2400000.5;
      float inttime = (float)((double)integ.interval_ns * 1e-9);

      /* Apparent coordinates & GAST/LST via SOFA.
       * iauAtci13 returns CIRS right ascension (ri) measured from the CIO;
       * subtract the equation of the origins (eo) to obtain equinox-based
       * apparent RA matching GAST and LST. */
      double ri = ra_rad, obsdec = dec_rad, eo = 0.0;
      iauAtci13(ra_rad, dec_rad, 0.0, 0.0, 0.0, 0.0, 2400000.5, mjd,
                &ri, &obsdec, &eo);
      double obsra = iauAnp(ri - eo);
      double gast = iauGmst06(2400000.5, mjd, 2400000.5, mjd) +
                    iauEe06a(2400000.5, mjd);
      double lst = fmod(gast + lon_d, 2.0 * M_PI);
      if (lst < 0.0) lst += 2.0 * M_PI;
      double local_ha = lst - obsra;
      double parang = atan2(sin(local_ha),
                            tan(lat_d) * cos(obsdec) - sin(obsdec) * cos(local_ha));
      float chi_f = (float)(parang + (double)evector_f);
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

      /* Weather if available (timeInterval.start is midpoint, matching atasdm/ALMA) */
      for (WeatherTable *w = ds->asdm.weather_table_head; w != NULL; w = w->next) {
        ArrayTime wt0 = w->timeInterval.start;
        Interval wdur = w->timeInterval.duration;
        bool match = false;
        if (wdur > 0) {
          ArrayTime half = (ArrayTime)wdur / 2;
          ArrayTime lo = (wt0 > half) ? (wt0 - half) : 0;
          ArrayTime hi = wt0 + ((ArrayTime)wdur - half);
          match = (integ.mid_time >= lo && integ.mid_time <= hi);
        } else {
          match = (integ.mid_time == wt0);
        }
        if (match) {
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

      /* SysCal Tsys matched by antenna, spectral window, and integration time;
       * indexed by Miriad antenna number (1..nants) with stride nants per window.
       * Present antennas fall back to nominal 30 K when no matching row exists;
       * unpopulated antenna slots remain 0 K. */
      if (!notsys && nants > 0) {
        float tsys_arr[MAX_ANT * MAXWIN];
        float xtsys_arr[MAX_ANT * MAXWIN];
        float ytsys_arr[MAX_ANT * MAXWIN];
        int n_tsys = nspect * nants;
        memset(tsys_arr, 0, (size_t)n_tsys * sizeof(float));
        memset(xtsys_arr, 0, (size_t)n_tsys * sizeof(float));
        memset(ytsys_arr, 0, (size_t)n_tsys * sizeof(float));
        for (int w = 0; w < nspect; w++) {
          for (int a = 0; a < cd_nant; a++) {
            int mnum = cd_miriad_ant[a];
            if (mnum < 1 || mnum > nants || mnum > MAX_ANT) continue;
            double sum_tx = 0.0, sum_ty = 0.0;
            int weight_sum = 0;
            for (int si = 0; si < wins[w].n_slices; si++) {
              SelectedSpwSlice *sl = &slices[wins[w].slice_idx[si]];
              float stx = 0.0f, sty = 0.0f;
              if (find_syscal_tsys(ds, cd->antennaId[a].id, sl->sw_id,
                                   integ.mid_time, &stx, &sty)) {
                int wt = (sl->nchan > 0) ? sl->nchan : 1;
                sum_tx += (double)stx * wt;
                sum_ty += (double)sty * wt;
                weight_sum += wt;
              }
            }
            float tx = (weight_sum > 0) ? (float)(sum_tx / weight_sum) : 30.0f;
            float ty = (weight_sum > 0) ? (float)(sum_ty / weight_sum) : 30.0f;
            int idx = w * nants + (mnum - 1);
            xtsys_arr[idx] = tx;
            ytsys_arr[idx] = ty;
            tsys_arr[idx] = sqrtf(fmaxf(tx * ty, 0.0f));
          }
        }
        uvputvrr_c(tno, "xtsys", xtsys_arr, n_tsys);
        uvputvrr_c(tno, "ytsys", ytsys_arr, n_tsys);
        uvputvrr_c(tno, "systemp", tsys_arr, n_tsys);
      }

      /* Cross-correlations: skip when BDF has no cross-data payload */
      if (bhdr.correlation_mode != CORRELATIONMODE_AUTO_ONLY &&
          integ.cross_data != NULL && integ.cross_num_floats > 0) {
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
            int m1 = cd_miriad_ant[i1];
            int m2 = cd_miriad_ant[i2];
            int id1 = cd->antennaId[i1].id;
            int id2 = cd->antennaId[i2].id;
            bool swapped = (m1 > m2);
            double bx = ant_xyz[a2][0] - ant_xyz[a1][0];
            double by = ant_xyz[a2][1] - ant_xyz[a1][1];
            double bz = ant_xyz[a2][2] - ant_xyz[a1][2];

            double preamble[5];
            preamble[0] = ns_per_m * (bx * sha + by * cha);
            preamble[1] = ns_per_m * (-bx * sdec * cha + by * sdec * sha + bz * cdec);
            preamble[2] = ns_per_m * (bx * cdec * cha - by * cdec * sha + bz * sdec);
            if (swapped) {
              preamble[0] = -preamble[0];
              preamble[1] = -preamble[1];
              preamble[2] = -preamble[2];
              int tmp_m = m1; m1 = m2; m2 = tmp_m;
            }
            preamble[3] = jd;
            preamble[4] = (double)(256 * m1 + m2);

            uvputvri_c(tno, "npol", &npol, 1);
            for (int p = 0; p < npol; p++) {
              StokesParameter st = pol_tbl->corrType[p];
              StokesParameter st_out = st;
              int p_src = p;
              if (swapped) {
                StokesParameter st_want = swap_cross_hand(st);
                bool found_swap = false;
                for (int pk = 0; pk < npol; pk++) {
                  if (pol_tbl->corrType[pk] == st_want) {
                    p_src = pk;
                    found_swap = true;
                    break;
                  }
                }
                if (!found_swap) {
                  st_out = st_want;
                }
              }
              int polcode = stokes_to_miriad_pol(st_out);
              uvputvri_c(tno, "pol", &polcode, 1);

              int out_ch = 0;
              for (int w = 0; w < nspect; w++) {
                for (int si = 0; si < wins[w].n_slices; si++) {
                  SelectedSpwSlice *sl = &slices[wins[w].slice_idx[si]];
                  double inv_scale = 1.0;
                  if (bhdr.cross_data_type != CROSSDATATYPES_FLOAT &&
                      isfinite(sl->scale_factor) && sl->scale_factor != 0.0) {
                    inv_scale = 1.0 / sl->scale_factor;
                  }
                  for (int ch = 0; ch < sl->nchan; ch++, out_ch++) {
                    int flat_ch = sl->chan_offset_in_bdf + ch;
                    size_t eidx = bdf_flat_index(
                        bhdr.axes_cross, bhdr.num_axes_cross,
                        n_bl, bdf_num_spw, total_bdf_chan, npol,
                        bl, sl->bdf_sw, flat_ch, p_src);
                    int good = 1;
                    if ((2 * eidx + 1) < integ.cross_num_floats) {
                      float re = (float)((double)integ.cross_data[2 * eidx] * inv_scale);
                      float im = (float)((double)integ.cross_data[2 * eidx + 1] * inv_scale);
                      vis_buf[2 * out_ch]     = re;
                      vis_buf[2 * out_ch + 1] = swapped ? -im : im;
                    } else {
                      vis_buf[2 * out_ch] = 0.0f;
                      vis_buf[2 * out_ch + 1] = 0.0f;
                      good = 0;
                    }
                    if (integ.flags != NULL && integ.flags_num > 0) {
                      if (flg_has_bal) {
                        int n_flg_items = (flg_has_ant && flg_ant_npol == flg_cross_npol)
                                              ? (n_bl + cd_nant)
                                              : n_bl;
                        int fp1 = 0, fp2 = 0;
                        if (flg_has_pol) {
                          if (flg_cross_npol == 2 && npol == 4) {
                            stokes_receptors(pol_tbl->corrType[p_src], &fp1, &fp2);
                          } else {
                            fp1 = fp2 = (p_src < flg_cross_npol) ? p_src : 0;
                          }
                        }
                        size_t fidx1 = bdf_flat_index(
                            bhdr.axes_flags, bhdr.num_axes_flags,
                            n_flg_items, bdf_num_spw, total_bdf_chan, flg_cross_npol,
                            bl, sl->bdf_sw, flat_ch, fp1);
                        size_t fidx2 = bdf_flat_index(
                            bhdr.axes_flags, bhdr.num_axes_flags,
                            n_flg_items, bdf_num_spw, total_bdf_chan, flg_cross_npol,
                            bl, sl->bdf_sw, flat_ch, fp2);
                        if ((fidx1 < integ.flags_num && integ.flags[fidx1] != 0) ||
                            (fidx2 < integ.flags_num && integ.flags[fidx2] != 0)) {
                          good = 0;
                        }
                      } else if (flg_has_ant) {
                        int r1 = 0, r2 = 0;
                        if (flg_has_pol) {
                          if (flg_ant_npol == 2) {
                            stokes_receptors(pol_tbl->corrType[p_src], &r1, &r2);
                          } else {
                            r1 = r2 = (p_src < flg_ant_npol) ? p_src : 0;
                          }
                        }
                        size_t fidx1 = bdf_flat_index(
                            bhdr.axes_flags, bhdr.num_axes_flags,
                            cd_nant, bdf_num_spw, total_bdf_chan, flg_ant_npol,
                            i1, sl->bdf_sw, flat_ch, r1);
                        size_t fidx2 = bdf_flat_index(
                            bhdr.axes_flags, bhdr.num_axes_flags,
                            cd_nant, bdf_num_spw, total_bdf_chan, flg_ant_npol,
                            i2, sl->bdf_sw, flat_ch, r2);
                        if ((fidx1 < integ.flags_num && integ.flags[fidx1] != 0) ||
                            (fidx2 < integ.flags_num && integ.flags[fidx2] != 0)) {
                          good = 0;
                        }
                      }
                    }
                    if (good && xml_flag_matches(ds, integ.mid_time, id1, id2,
                                                 sl->sw_id, ch, st)) {
                      good = 0;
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
      }

      /* Autocorrelations if enabled and autoData present */
      if (!noauto && integ.auto_data != NULL && integ.auto_num_floats > 0) {
        int auto_npol = auto_npol_hdr;
        for (int a = 0; a < cd_nant; a++) {
          double preamble[5] = {
              0.0, 0.0, 0.0, jd, (double)(256 * cd_miriad_ant[a] + cd_miriad_ant[a])};
          uvputvri_c(tno, "npol", &auto_npol, 1);
          for (int p = 0; p < auto_npol; p++) {
            StokesParameter st = (bhdr.num_spw > 0 && p < bhdr.spws[0].num_sd_pol)
                                     ? bhdr.spws[0].sd_pol_products[p]
                                     : pol_tbl->corrType[p];
            int polcode = stokes_to_miriad_pol(st);
            uvputvri_c(tno, "pol", &polcode, 1);
            int out_ch = 0;
            for (int w = 0; w < nspect; w++) {
              for (int si = 0; si < wins[w].n_slices; si++) {
                SelectedSpwSlice *sl = &slices[wins[w].slice_idx[si]];
                for (int ch = 0; ch < sl->nchan; ch++, out_ch++) {
                  int flat_ch = sl->chan_offset_in_bdf + ch;
                  size_t eidx = bdf_flat_index(
                      bhdr.axes_auto, bhdr.num_axes_auto,
                      cd_nant, bdf_num_spw, total_bdf_chan, auto_npol,
                      a, sl->bdf_sw, flat_ch, p);
                  int good = 0;
                  if (eidx < integ.auto_num_floats && isfinite(integ.auto_data[eidx])) {
                    vis_buf[2 * out_ch] = integ.auto_data[eidx];
                    vis_buf[2 * out_ch + 1] = 0.0f;
                    good = 1;
                  } else {
                    vis_buf[2 * out_ch] = 0.0f;
                    vis_buf[2 * out_ch + 1] = 0.0f;
                  }
                  if (good && integ.flags != NULL && integ.flags_num > 0 && flg_has_ant) {
                    if (flg_has_bal && flg_ant_npol != flg_cross_npol) {
                      /* Heterogeneous ALMA BAL+ANT flags: BAL block precedes ANT block */
                      size_t bal_offset = (size_t)n_bl * (size_t)flg_freq_slots * (size_t)flg_cross_npol;
                      size_t fidx = bal_offset + bdf_flat_index(
                          bhdr.axes_flags, bhdr.num_axes_flags,
                          cd_nant, bdf_num_spw, total_bdf_chan, flg_ant_npol,
                          a, sl->bdf_sw, flat_ch, flg_has_pol ? p : 0);
                      if (fidx < integ.flags_num && integ.flags[fidx] != 0) {
                        good = 0;
                      }
                    } else {
                      int n_flg_items = flg_has_bal ? (n_bl + cd_nant) : cd_nant;
                      int item_idx = flg_has_bal ? (n_bl + a) : a;
                      int r1 = 0, r2 = 0;
                      if (flg_has_pol) {
                        if (flg_ant_npol == 2) {
                          stokes_receptors(st, &r1, &r2);
                        } else {
                          r1 = r2 = (p < flg_ant_npol) ? p : 0;
                        }
                      }
                      size_t fidx1 = bdf_flat_index(
                          bhdr.axes_flags, bhdr.num_axes_flags,
                          n_flg_items, bdf_num_spw, total_bdf_chan, flg_ant_npol,
                          item_idx, sl->bdf_sw, flat_ch, r1);
                      size_t fidx2 = bdf_flat_index(
                          bhdr.axes_flags, bhdr.num_axes_flags,
                          n_flg_items, bdf_num_spw, total_bdf_chan, flg_ant_npol,
                          item_idx, sl->bdf_sw, flat_ch, r2);
                      if ((fidx1 < integ.flags_num && integ.flags[fidx1] != 0) ||
                          (fidx2 < integ.flags_num && integ.flags[fidx2] != 0)) {
                        good = 0;
                      }
                    }
                  }
                  if (good && xml_flag_matches(ds, integ.mid_time,
                                               cd->antennaId[a].id,
                                               cd->antennaId[a].id,
                                               sl->sw_id, ch, st)) {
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

      bdf_integration_free(&integ);
    }

    if (err.errorcode != ASDMLIB_ERROR_NO_ERROR) {
      char errmsg[2048];
      snprintf(errmsg, sizeof(errmsg),
               "Failed reading BDF '%s' in ASDM dataset '%s': %s.",
               mrow->dataUID.entity_uid, in_paths[in_idx],
               asdm_error_string(&err));
      bug_c('f', errmsg);
    }
    if (n_integ == 0) {
      char errmsg[2048];
      snprintf(errmsg, sizeof(errmsg),
               "BDF '%s' in ASDM dataset '%s' contained zero integrations.",
               mrow->dataUID.entity_uid, in_paths[in_idx]);
      bug_c('f', errmsg);
    }
    if (mrow->numIntegration > 0 && n_integ < mrow->numIntegration) {
      char errmsg[2048];
      snprintf(errmsg, sizeof(errmsg),
               "BDF '%s' in ASDM dataset '%s' contained %d integration(s), "
               "fewer than Main.xml numIntegration=%d.",
               mrow->dataUID.entity_uid, in_paths[in_idx],
               n_integ, mrow->numIntegration);
      bug_c('f', errmsg);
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
