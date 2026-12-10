/************************************************************************/
/*= asdmlod -- Load BIGCAT/ATCA ASDM visibility data into Miriad.       */
/*& jbs                                                                 */
/*: data transfer                                                       */
/*+
        ASDMLOD is a Miriad task that converts an ALMA/ATCA Science Data
        Model (ASDM) dataset (such as those written by BIGCAT's atasdm
        library) into a Miriad visibility dataset.

@ in
        The input ASDM dataset directory (containing raw/ASDM.xml or
        ASDM.xml). No default.

@ out
        The name of the output Miriad visibility dataset. No default.

@ ifsel
        Comma-separated list of 1-based spectral window (IF) indices to
        select. Default is to load all spectral windows.

@ options
        Task enrichment options. Minimum match is active:
          noauto    Discard autocorrelation data.
          notsys    Do not attach SysCal / SysPower system temperatures.
                                                                        */
/*-                                                                     */
/************************************************************************/

#include <ctype.h>
#include <math.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "asdm/asdm.h"
#include "include/dataset.h"
#include "include/errors.h"
#include "miriad.h"
#include "sofa.h"
#include "tables/readers.h"

#define C_M_S 299792458.0
#define ATCA_LAT_RAD (-30.3128846 * M_PI / 180.0)
#define ATCA_LON_RAD (149.5501388 * M_PI / 180.0)
#define ATCA_HEIGHT_M 237.0
#define MAX_SPW 128
#define MAX_ANT 64
#define MAX_POL 4

static int stokes_to_miriad_pol(StokesParameter s) {
  switch (s) {
  case STOKESPARAMETER_I:
    return 1;
  case STOKESPARAMETER_Q:
    return 2;
  case STOKESPARAMETER_U:
    return 3;
  case STOKESPARAMETER_V:
    return 4;
  case STOKESPARAMETER_RR:
    return -1;
  case STOKESPARAMETER_LL:
    return -2;
  case STOKESPARAMETER_RL:
    return -3;
  case STOKESPARAMETER_LR:
    return -4;
  case STOKESPARAMETER_XX:
    return -5;
  case STOKESPARAMETER_YY:
    return -6;
  case STOKESPARAMETER_XY:
    return -7;
  case STOKESPARAMETER_YX:
    return -8;
  default:
    return -5;
  }
}

static StationTable *find_station(DataSet *ds, int station_id) {
  for (StationTable *s = ds->asdm.station_table_head; s != NULL; s = s->next) {
    if (s->stationId.id == station_id)
      return s;
  }
  return NULL;
}

static ConfigDescriptionTable *find_configdesc(DataSet *ds, int cd_id) {
  for (ConfigDescriptionTable *c = ds->asdm.configdescription_table_head;
       c != NULL; c = c->next) {
    if (c->configDescriptionId.id == cd_id)
      return c;
  }
  return NULL;
}

static DataDescriptionTable *find_datadesc(DataSet *ds, int dd_id) {
  for (DataDescriptionTable *d = ds->asdm.datadescription_table_head; d != NULL;
       d = d->next) {
    if (d->dataDescriptionId.id == dd_id)
      return d;
  }
  return NULL;
}

static SpectralWindowTable *find_spw(DataSet *ds, int sw_id) {
  for (SpectralWindowTable *s = ds->asdm.spectralwindow_table_head; s != NULL;
       s = s->next) {
    if (s->spectralWindowId.id == sw_id)
      return s;
  }
  return NULL;
}

static PolarizationTable *find_pol(DataSet *ds, int pol_id) {
  for (PolarizationTable *p = ds->asdm.polarization_table_head; p != NULL;
       p = p->next) {
    if (p->polarizationId.id == pol_id)
      return p;
  }
  return NULL;
}

static FieldTable *find_field(DataSet *ds, int field_id) {
  for (FieldTable *f = ds->asdm.field_table_head; f != NULL; f = f->next) {
    if (f->fieldId.id == field_id)
      return f;
  }
  return NULL;
}

static SourceTable *find_source(DataSet *ds, int source_id) {
  for (SourceTable *s = ds->asdm.source_table_head; s != NULL; s = s->next) {
    if (s->sourceId == source_id)
      return s;
  }
  return NULL;
}

static AntennaTable *find_antenna(DataSet *ds, int ant_id) {
  for (AntennaTable *a = ds->asdm.antenna_table_head; a != NULL; a = a->next) {
    if (a->antennaId.id == ant_id)
      return a;
  }
  return NULL;
}

static bool spw_selected(int idx1, const bool *sel_mask, bool has_sel) {
  if (!has_sel)
    return true;
  if (idx1 < 1 || idx1 > MAX_SPW)
    return false;
  return sel_mask[idx1];
}

/* Compute flat index in BDF crossData / autoData / flags given axis order.
 * Returns linear element index (before *2 for complex crossData).
 */
static size_t bdf_element_index(const AxisName *axes, int n_axes,
                                int n_bal_or_ant, int n_spw, int n_chan,
                                int n_pol, int bal_ant_idx, int spw_idx,
                                int chan_idx, int pol_idx, bool has_pol_axis) {
  size_t idx = 0;
  for (int a = 0; a < n_axes; a++) {
    int len = 1;
    int pos = 0;
    switch (axes[a]) {
    case AXISNAME_TIM:
    case AXISNAME_BAB:
    case AXISNAME_BIN:
    case AXISNAME_APC:
      len = 1;
      pos = 0;
      break;
    case AXISNAME_BAL:
    case AXISNAME_ANT:
    case AXISNAME_BALANT:
      len = n_bal_or_ant;
      pos = bal_ant_idx;
      break;
    case AXISNAME_SPW:
      len = n_spw;
      pos = spw_idx;
      break;
    case AXISNAME_SPP:
      len = n_chan;
      pos = chan_idx;
      break;
    case AXISNAME_POL:
      if (!has_pol_axis)
        continue;
      len = n_pol;
      pos = pol_idx;
      break;
    default:
      len = 1;
      pos = 0;
      break;
    }
    idx = idx * (size_t)len + (size_t)pos;
  }
  return idx;
}

int main(int argc, char *argv[]) {
  char in_path[1024] = "";
  char out_path[1024] = "";
  char ifsel_str[256] = "";
  char options_str[256] = "";

  keyini_c(argc, argv);
  keya_c("in", in_path, "");
  keya_c("out", out_path, "");
  keya_c("ifsel", ifsel_str, "");
  keya_c("options", options_str, "");
  keyfin_c();

  if (in_path[0] == '\0' || out_path[0] == '\0') {
    bug_c('f', "Both 'in' and 'out' parameters must be specified.");
  }

  bool noauto = (strstr(options_str, "noauto") != NULL);
  bool notsys = (strstr(options_str, "notsys") != NULL);

  bool sel_mask[MAX_SPW + 1];
  memset(sel_mask, 0, sizeof(sel_mask));
  bool has_sel = false;
  if (ifsel_str[0] != '\0') {
    has_sel = true;
    char *tok = strtok(ifsel_str, ", ");
    while (tok != NULL) {
      int v = atoi(tok);
      if (v >= 1 && v <= MAX_SPW)
        sel_mask[v] = true;
      tok = strtok(NULL, ", ");
    }
  }

  asdmlib_err err;
  memset(&err, 0, sizeof(err));
  int ds_fd = dataset_open_read(in_path, &err);
  if (ds_fd < 0) {
    bug_c('f', "Failed to open ASDM dataset.");
  }
  DataSet *ds = dataset_get(ds_fd, &err);
  if (ds == NULL) {
    bug_c('f', "Failed to access ASDM dataset structure.");
  }

  int tno = 0;
  uvopen_c(&tno, out_path, "new");
  uvset_c(tno, "corr", "r", 0, 0.0, 0.0, 0.0);
  uvset_c(tno, "preamble", "uvw/time/baseline", 0, 0.0, 0.0, 0.0);

  /* Telescope & site metadata */
  const char *telescop =
      (ds->telescope_name[0] != '\0') ? ds->telescope_name : "ATCA";
  const char *observer = "BIGCAT";
  const char *project = "BIGCAT";
  const char *sctype = "ATCA";
  if (ds->asdm.execblock_table_head != NULL) {
    ExecBlockTable *eb = ds->asdm.execblock_table_head;
    if (eb->telescopeName[0] != '\0')
      telescop = eb->telescopeName;
    if (eb->observerName[0] != '\0')
      observer = eb->observerName;
    if (eb->configName[0] != '\0')
      sctype = eb->configName;
    if (eb->projectUID.entity_uid[0] != '\0')
      project = eb->projectUID.entity_uid;
  }

  float epoch_f = 2000.0f;
  float vsource_f = 0.0f;
  double lat_d = ATCA_LAT_RAD;
  double lon_d = ATCA_LON_RAD;
  double height_d = ATCA_HEIGHT_M;
  float evector_f = (float)(M_PI / 4.0);
  int mount_i = 0;
  float jyperk_f = 13.0f;

  uvputvrr_c(tno, "epoch", &epoch_f, 1);
  uvputvrr_c(tno, "vsource", &vsource_f, 1);
  uvputvrd_c(tno, "latitud", &lat_d, 1);
  uvputvrd_c(tno, "longitu", &lon_d, 1);
  uvputvrd_c(tno, "height", &height_d, 1);
  uvputvrr_c(tno, "evector", &evector_f, 1);
  uvputvri_c(tno, "mount", &mount_i, 1);
  uvputvra_c(tno, "veltype", "VELO-LSR");
  uvputvra_c(tno, "telescop", telescop);
  uvputvra_c(tno, "instrume", "BIGCAT");
  uvputvra_c(tno, "observer", observer);
  uvputvra_c(tno, "project", project);
  uvputvra_c(tno, "sctype", sctype);
  uvputvrr_c(tno, "jyperk", &jyperk_f, 1);

  /* Reference XYZ at ATCA Narrabri via SOFA */
  double xyzref[3] = {0.0, 0.0, 0.0};
  iauGd2gc(1, lon_d, lat_d, height_d, xyzref);
  double r_xy = hypot(xyzref[0], xyzref[1]);
  double cost = (r_xy > 0.0) ? xyzref[0] / r_xy : 1.0;
  double sint = (r_xy > 0.0) ? xyzref[1] / r_xy : 0.0;
  double z0 = xyzref[2];

  /* Build antenna table */
  int nants = 0;
  int ant_ids[MAX_ANT];
  double ant_xyz[MAX_ANT][3];
  for (AntennaTable *a = ds->asdm.antenna_table_head;
       a != NULL && nants < MAX_ANT; a = a->next) {
    StationTable *st = find_station(ds, a->stationId.id);
    ant_ids[nants] = a->antennaId.id;
    for (int k = 0; k < 3; k++) {
      ant_xyz[nants][k] = a->position[k] + (st ? st->position[k] : 0.0);
    }
    nants++;
  }
  if (nants > 0) {
    double antpos[3 * MAX_ANT];
    double ns_per_m = 1e9 / C_M_S;
    for (int i = 0; i < nants; i++) {
      double x = ant_xyz[i][0], y = ant_xyz[i][1], z = ant_xyz[i][2];
      if (fabs(x) + fabs(y) + fabs(z) == 0.0) {
        antpos[i] = antpos[i + nants] = antpos[i + 2 * nants] = 999999.0;
      } else {
        antpos[i] = ns_per_m * (x * cost + y * sint - r_xy);
        antpos[i + nants] = ns_per_m * (-x * sint + y * cost);
        antpos[i + 2 * nants] = ns_per_m * (z - z0);
      }
    }
    uvputvri_c(tno, "nants", &nants, 1);
    uvputvrd_c(tno, "antpos", antpos, 3 * nants);
  }

  /* Process each MainTable row (each subscan / BDF file) */
  int total_records = 0;
  for (MainTable *mrow = ds->asdm.main_table_head; mrow != NULL;
       mrow = mrow->next) {
    ConfigDescriptionTable *cd =
        find_configdesc(ds, mrow->configDescriptionId.id);
    if (cd == NULL)
      continue;

    /* Map ConfigDescription antennas to our ant_xyz indices */
    int cd_nant = cd->numAntenna;
    int cd_ant_idx[MAX_ANT];
    for (int i = 0; i < cd_nant && i < MAX_ANT; i++) {
      cd_ant_idx[i] = i;
      for (int j = 0; j < nants; j++) {
        if (ant_ids[j] == cd->antennaId[i].id) {
          cd_ant_idx[i] = j;
          break;
        }
      }
    }

    /* Spectral windows & polarizations for this ConfigDescription */
    int nspect = 0;
    int spw_bdf_idx[MAX_SPW];
    int ischan[MAX_SPW], nschan[MAX_SPW];
    double sfreq[MAX_SPW], sdf[MAX_SPW], restfreq[MAX_SPW];
    int total_chan = 0;
    PolarizationTable *pol_tbl = NULL;

    for (int d = 0; d < cd->numDataDescription && nspect < MAX_SPW; d++) {
      DataDescriptionTable *dd = find_datadesc(ds, cd->dataDescriptionId[d].id);
      if (dd == NULL ||
          dd->dataDescriptionType != DATADESCRIPTION_TYPE_POLARIZATION)
        continue;
      SpectralWindowTable *sw = find_spw(ds, dd->spectralWindowId.id);
      if (sw == NULL)
        continue;
      if (pol_tbl == NULL)
        pol_tbl = find_pol(ds, dd->polarizationId.id);

      if (!spw_selected(d + 1, sel_mask, has_sel))
        continue;

      int nc = (int)sw->numChan;
      double step_hz = sw->chanFreqStep;
      if (step_hz == 0.0 && sw->numChan > 1) {
        step_hz = sw->totBandwidth / (double)(sw->numChan - 1);
      }
      double start_hz = (sw->chanFreqArray != NULL) ? sw->chanFreqArray[0]
                                                    : sw->chanFreqStart;
      if (start_hz == 0.0)
        start_hz = sw->refFreq;

      spw_bdf_idx[nspect] = d;
      ischan[nspect] = total_chan + 1;
      nschan[nspect] = nc;
      sdf[nspect] = step_hz * 1e-9;
      sfreq[nspect] = start_hz * 1e-9;
      restfreq[nspect] = sw->refFreq * 1e-9;
      total_chan += nc;
      nspect++;
    }
    if (nspect == 0 || total_chan == 0 || pol_tbl == NULL)
      continue;

    uvputvri_c(tno, "nspect", &nspect, 1);
    uvputvri_c(tno, "ischan", ischan, nspect);
    uvputvri_c(tno, "nschan", nschan, nspect);
    uvputvrd_c(tno, "sfreq", sfreq, nspect);
    uvputvrd_c(tno, "sdf", sdf, nspect);
    uvputvrd_c(tno, "restfreq", restfreq, nspect);

    /* Field & Source coordinates */
    FieldTable *fld = find_field(ds, mrow->fieldId.id);
    SourceTable *src = (fld != NULL) ? find_source(ds, fld->sourceId) : NULL;
    const char *src_name =
        (src && src->sourceName[0])
            ? src->sourceName
            : (fld && fld->fieldName[0] ? fld->fieldName : "UNKNOWN");
    const char *calcode = (src && src->code[0])
                              ? src->code
                              : (fld && fld->code[0] ? fld->code : "");
    double ra_rad = 0.0, dec_rad = 0.0;
    if (fld && fld->phaseDir && fld->phaseDir[0]) {
      ra_rad = fld->phaseDir[0][0];
      dec_rad = fld->phaseDir[0][1];
    } else if (src) {
      ra_rad = src->direction[0];
      dec_rad = src->direction[1];
    }
    uvputvra_c(tno, "source", src_name);
    uvputvra_c(tno, "calcode", calcode);
    uvputvrd_c(tno, "ra", &ra_rad, 1);
    uvputvrd_c(tno, "dec", &dec_rad, 1);
    uvputvrd_c(tno, "pntra", &ra_rad, 1);
    uvputvrd_c(tno, "pntdec", &dec_rad, 1);

    /* Open BDF file */
    BdfHeader bhdr;
    BdfReader *br = bdf_reader_open(ds, mrow->dataUID.entity_uid, &bhdr, &err);
    if (br == NULL) {
      memset(&err, 0, sizeof(err));
      continue;
    }

    int npol = pol_tbl->numCorr;
    if (npol > MAX_POL)
      npol = MAX_POL;
    int n_bl = (cd_nant * (cd_nant - 1)) / 2;
    float *vis_buf = (float *)malloc((size_t)(2 * total_chan) * sizeof(float));
    int *flg_buf = (int *)malloc((size_t)total_chan * sizeof(int));

    BdfIntegration integ;
    while (bdf_reader_next_integration(br, &integ, &err)) {
      double mjd = (double)integ.mid_time / 86400.0e9;
      double jd = mjd + 2400000.5;
      float inttime = (float)((double)integ.interval_ns * 1e-9);

      /* Apparent coordinates & GAST/LST via SOFA */
      double obsra = ra_rad, obsdec = dec_rad, eo = 0.0;
      iauAtci13(ra_rad, dec_rad, 0.0, 0.0, 0.0, 0.0, 2400000.5, mjd, &obsra,
                &obsdec, &eo);
      double gast =
          iauGmst06(2400000.5, mjd, 2400000.5, mjd) + iauEe06a(2400000.5, mjd);
      double lst = fmod(gast + lon_d, 2.0 * M_PI);
      if (lst < 0.0)
        lst += 2.0 * M_PI;

      uvputvrd_c(tno, "obsra", &obsra, 1);
      uvputvrd_c(tno, "obsdec", &obsdec, 1);
      uvputvrd_c(tno, "lst", &lst, 1);
      uvputvrr_c(tno, "inttime", &inttime, 1);

      /* Weather if available */
      for (WeatherTable *w = ds->asdm.weather_table_head; w != NULL;
           w = w->next) {
        if (integ.mid_time >= w->timeInterval.start &&
            integ.mid_time <=
                w->timeInterval.start + (ArrayTime)w->timeInterval.duration) {
          float airtemp = (float)w->temperature;
          float pressmb = (float)w->pressure;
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

      /* SysCal Tsys if available and not disabled */
      if (!notsys && ds->asdm.syscal_table_head != NULL) {
        float tsys_arr[MAX_ANT * MAX_SPW];
        float xtsys_arr[MAX_ANT * MAX_SPW];
        float ytsys_arr[MAX_ANT * MAX_SPW];
        bool any_tsys = false;
        for (int s = 0; s < nspect; s++) {
          for (int a = 0; a < cd_nant; a++) {
            float tx = 30.0f, ty = 30.0f;
            for (SysCal *sc = ds->asdm.syscal_table_head; sc != NULL;
                 sc = sc->next) {
              if (sc->antennaId.id == cd->antennaId[a].id && sc->tsysFlag &&
                  sc->tsysSpectrum) {
                tx = (float)sc->tsysSpectrum[0][0];
                ty = (sc->numReceptor > 1) ? (float)sc->tsysSpectrum[1][0] : tx;
                any_tsys = true;
                break;
              }
            }
            xtsys_arr[s * cd_nant + a] = tx;
            ytsys_arr[s * cd_nant + a] = ty;
            tsys_arr[s * cd_nant + a] = sqrtf(fmaxf(tx * ty, 0.0f));
          }
        }
        if (any_tsys) {
          uvputvrr_c(tno, "xtsys", xtsys_arr, nspect * cd_nant);
          uvputvrr_c(tno, "ytsys", ytsys_arr, nspect * cd_nant);
          uvputvrr_c(tno, "systemp", tsys_arr, nspect * cd_nant);
        }
      }

      /* Cross-correlations: loop i2 = 1..cd_nant-1, i1 = 0..i2-1 */
      double ha = gast - obsra;
      double sha = sin(ha), cha = cos(ha);
      double sdec = sin(obsdec), cdec = cos(obsdec);
      double ns_per_m = 1e9 / C_M_S;

      int bl = 0;
      for (int i1 = 0; i1 < cd_nant; i1++) {
        for (int i2 = i1 + 1; i2 < cd_nant; i2++, bl++) {
          int a1 = cd_ant_idx[i1];
          int a2 = cd_ant_idx[i2];
          double bx = ant_xyz[a1][0] - ant_xyz[a2][0];
          double by = ant_xyz[a1][1] - ant_xyz[a2][1];
          double bz = ant_xyz[a1][2] - ant_xyz[a2][2];

          double preamble[5];
          preamble[0] = ns_per_m * (bx * sha + by * cha);
          preamble[1] =
              ns_per_m * (-bx * sdec * cha + by * sdec * sha + bz * cdec);
          preamble[2] =
              ns_per_m * (bx * cdec * cha - by * cdec * sha + bz * sdec);
          preamble[3] = jd;
          preamble[4] = (double)(256 * (i1 + 1) + (i2 + 1));

          uvputvri_c(tno, "npol", &npol, 1);
          for (int p = 0; p < npol; p++) {
            int polcode = stokes_to_miriad_pol(pol_tbl->corrType[p]);
            uvputvri_c(tno, "pol", &polcode, 1);

            int out_ch = 0;
            for (int s = 0; s < nspect; s++) {
              int bdf_sw = spw_bdf_idx[s];
              int nch = nschan[s];
              for (int ch = 0; ch < nch; ch++, out_ch++) {
                size_t eidx = bdf_element_index(
                    bhdr.axes_cross, bhdr.num_axes_cross, n_bl, bhdr.num_spw,
                    nch, npol, bl, bdf_sw, ch, p, true);
                if (integ.cross_data &&
                    (2 * eidx + 1) < integ.cross_num_floats) {
                  vis_buf[2 * out_ch] = integ.cross_data[2 * eidx];
                  vis_buf[2 * out_ch + 1] = integ.cross_data[2 * eidx + 1];
                } else {
                  vis_buf[2 * out_ch] = 0.0f;
                  vis_buf[2 * out_ch + 1] = 0.0f;
                }
                int good = 1;
                if (integ.flags) {
                  size_t fidx = bdf_element_index(
                      bhdr.axes_flags, bhdr.num_axes_flags, n_bl, bhdr.num_spw,
                      nch, npol, bl, bdf_sw, ch, p, false);
                  if (fidx < integ.flags_num && integ.flags[fidx] != 0) {
                    /* Note: atasdm initializes flags to ALL_PURPOSE_ERROR
                     * unless cleared */
                    good = (integ.flags[fidx] == 0) ? 1 : 0;
                  }
                }
                flg_buf[out_ch] = good;
              }
            }
            uvwrite_c(tno, preamble, vis_buf, flg_buf, total_chan);
            total_records++;
          }
        }
      }

      /* Autocorrelations if enabled and autoData present */
      if (!noauto && integ.auto_data != NULL && integ.auto_num_floats > 0) {
        for (int a = 0; a < cd_nant; a++) {
          double preamble[5] = {0.0, 0.0, 0.0, jd,
                                (double)(256 * (a + 1) + (a + 1))};
          int auto_npol = (bhdr.num_spw > 0 && bhdr.spws[0].num_sd_pol > 0)
                              ? bhdr.spws[0].num_sd_pol
                              : 2;
          if (auto_npol > npol)
            auto_npol = npol;
          uvputvri_c(tno, "npol", &auto_npol, 1);
          for (int p = 0; p < auto_npol; p++) {
            int polcode = stokes_to_miriad_pol(pol_tbl->corrType[p]);
            uvputvri_c(tno, "pol", &polcode, 1);
            int out_ch = 0;
            for (int s = 0; s < nspect; s++) {
              int bdf_sw = spw_bdf_idx[s];
              int nch = nschan[s];
              for (int ch = 0; ch < nch; ch++, out_ch++) {
                size_t eidx = bdf_element_index(
                    bhdr.axes_auto, bhdr.num_axes_auto, cd_nant, bhdr.num_spw,
                    nch, auto_npol, a, bdf_sw, ch, p, true);
                if (eidx < integ.auto_num_floats) {
                  vis_buf[2 * out_ch] = integ.auto_data[eidx];
                  vis_buf[2 * out_ch + 1] = 0.0f;
                } else {
                  vis_buf[2 * out_ch] = 0.0f;
                  vis_buf[2 * out_ch + 1] = 0.0f;
                }
                flg_buf[out_ch] = 1;
              }
            }
            uvwrite_c(tno, preamble, vis_buf, flg_buf, total_chan);
            total_records++;
          }
        }
      }

      bdf_integration_free(&integ);
    }

    free(vis_buf);
    free(flg_buf);
    bdf_reader_close(br);
  }

  hisopen_c(tno, "write");
  hiswrite_c(tno, "ASDMLOD: Miriad ASDM loader for BIGCAT/ATCA");
  hisclose_c(tno);
  uvclose_c(tno);
  dataset_close(ds_fd, &err);

  printf("asdmlod: wrote %d visibility records to %s\n", total_records,
         out_path);
  return 0;
}
