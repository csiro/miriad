/*!
 * \file asdm_read.c
 * \brief Minimal read-only ASDM dataset open/get/close interface for Miriad asdmlod
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include "asdm/asdm.h"
#include "include/dataset.h"
#include "include/errors.h"
#include "include/memory.h"
#include "io/io.h"
#include "tables/antenna.h"
#include "tables/configdescription.h"
#include "tables/correlatormode.h"
#include "tables/datadescription.h"
#include "tables/execblock.h"
#include "tables/feed.h"
#include "tables/field.h"
#include "tables/flag.h"
#include "tables/main.h"
#include "tables/polarization.h"
#include "tables/processor.h"
#include "tables/readers.h"
#include "tables/receiver.h"
#include "tables/sbsummary.h"
#include "tables/scan.h"
#include "tables/source.h"
#include "tables/spectralwindow.h"
#include "tables/state.h"
#include "tables/station.h"
#include "tables/subscan.h"
#include "tables/switchcycle.h"
#include "tables/syscal.h"
#include "tables/syspower.h"
#include "tables/weather.h"

static DataSet **datasets = NULL;
static int num_datasets = 0;

int dataset_open_read(const char *dataset_path, asdmlib_err *error) {
  DataSet *ndata = NULL;
  int fd = -1;
  char norm_path[3 * ASDMLIB_DATASET_DIRECTORY_LENGTH];
  char check_asdm[3 * ASDMLIB_DATASET_DIRECTORY_LENGTH];

  if (error != NULL) {
    error->errorcode = ASDMLIB_ERROR_NO_ERROR;
    error->error_sourcefile = NULL;
    error->error_linenumber = 0;
    error->error_xml = NULL;
  }

  if ((dataset_path == NULL) || (strlen(dataset_path) == 0)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_DATASET_DIRECTORY_NOT_FOUND);
    return -1;
  }
  if (strlen(dataset_path) >= (2 * ASDMLIB_DATASET_DIRECTORY_LENGTH)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_OUTPUT_DIRECTORY_TOO_LONG);
    return -1;
  }

  strncpy(norm_path, dataset_path, sizeof(norm_path) - 1);
  norm_path[sizeof(norm_path) - 1] = '\0';
  remove_trailing_slashes(norm_path);

  /* If caller passed ".../raw", strip the trailing "/raw" */
  size_t plen = strlen(norm_path);
  const char *raw_suffix = "/" ASDMLIB_DATASET_RAW_DIRECTORY_NAME;
  size_t rlen = strlen(raw_suffix);
  if ((plen > rlen) && (strcmp(norm_path + plen - rlen, raw_suffix) == 0)) {
    norm_path[plen - rlen] = '\0';
  }

  /* Verify <norm_path>/raw/ASDM.xml exists */
  snprintf(check_asdm, sizeof(check_asdm), "%s/%s/ASDM.xml",
           norm_path, ASDMLIB_DATASET_RAW_DIRECTORY_NAME);
  if (access(check_asdm, F_OK) != 0) {
    /* Also allow norm_path == "raw" in current directory */
    snprintf(check_asdm, sizeof(check_asdm), "%s/ASDM.xml", norm_path);
    if (access(check_asdm, F_OK) != 0) {
      ASDMLIB_SETERROR(error, ASDMLIB_ERROR_DATASET_DIRECTORY_NOT_FOUND);
      return -1;
    }
  }

  /* Split into directory_base_name and directory_output_name */
  CALLOC(ndata, 1);
  char *last_slash = strrchr(norm_path, '/');
  if (last_slash != NULL) {
    size_t blen = (size_t)(last_slash - norm_path);
    if (blen == 0) {
      strncpy(ndata->directory_base_name, "/", ASDMLIB_DATASET_DIRECTORY_LENGTH - 1);
    } else {
      if (blen >= ASDMLIB_DATASET_DIRECTORY_LENGTH) {
        blen = ASDMLIB_DATASET_DIRECTORY_LENGTH - 1;
      }
      memcpy(ndata->directory_base_name, norm_path, blen);
      ndata->directory_base_name[blen] = '\0';
    }
    strncpy(ndata->directory_output_name, last_slash + 1,
            ASDMLIB_DATASET_DIRECTORY_LENGTH - 1);
  } else {
    strncpy(ndata->directory_base_name, ".", ASDMLIB_DATASET_DIRECTORY_LENGTH - 1);
    strncpy(ndata->directory_output_name, norm_path,
            ASDMLIB_DATASET_DIRECTORY_LENGTH - 1);
  }
  ndata->access_mode = ASDM_DATASET_MODE_READ_ONLY;

  /* Read all XML tables into ndata */
  read_dataset(ndata, error);
  if ((error != NULL) && (error->errorcode != ASDMLIB_ERROR_NO_ERROR)) {
    FREE(ndata);
    return -1;
  }

  for (int i = 0; i < num_datasets; i++) {
    if (datasets[i] == NULL) {
      fd = i;
      break;
    }
  }
  if (fd == -1) {
    num_datasets += 1;
    REALLOC(datasets, num_datasets);
    fd = num_datasets - 1;
  }
  datasets[fd] = ndata;
  return fd;
}

struct dataset_s *dataset_get(int dataset_fd, asdmlib_err *error) {
  if ((error != NULL) && (error->errorcode != ASDMLIB_ERROR_NO_ERROR)) {
    return NULL;
  }
  if ((dataset_fd < 0) || (dataset_fd >= num_datasets) || (datasets[dataset_fd] == NULL)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_INVALID_DATASET_FD);
    return NULL;
  }
  return datasets[dataset_fd];
}

void dataset_close(int dataset_fd, asdmlib_err *error) {
  IF_ASDMLIB_CHECK_ERROR_SET(error);

  if ((dataset_fd < 0) || (dataset_fd >= num_datasets)) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_INVALID_DATASET_FD);
    return;
  }

  if (datasets[dataset_fd] == NULL) {
    ASDMLIB_SETERROR(error, ASDMLIB_ERROR_DATASET_ALREADY_CLOSED);
    return;
  }

  free_AntennaTable(&datasets[dataset_fd]->asdm.antenna_table_head);
  free_ConfigDescriptionTable(&datasets[dataset_fd]->asdm.configdescription_table_head);
  free_CorrelatorModeTable(&datasets[dataset_fd]->asdm.correlatormode_table_head);
  free_DataDescriptionTable(&datasets[dataset_fd]->asdm.datadescription_table_head);
  free_ExecBlockTable(&datasets[dataset_fd]->asdm.execblock_table_head);
  free_FeedTable(&datasets[dataset_fd]->asdm.feed_table_head);
  free_FieldTable(&datasets[dataset_fd]->asdm.field_table_head);
  free_FlagTable(&datasets[dataset_fd]->asdm.flag_table_head);
  free_MainTable(&datasets[dataset_fd]->asdm.main_table_head);
  free_PolarizationTable(&datasets[dataset_fd]->asdm.polarization_table_head);
  free_ProcessorTable(&datasets[dataset_fd]->asdm.processor_table_head);
  free_ReceiverTable(&datasets[dataset_fd]->asdm.receiver_table_head);
  free_SBSummaryTable(&datasets[dataset_fd]->asdm.sbsummary_table_head);
  free_ScanTable(&datasets[dataset_fd]->asdm.scan_table_head);
  free_SourceTable(&datasets[dataset_fd]->asdm.source_table_head);
  free_SpectralWindowTable(&datasets[dataset_fd]->asdm.spectralwindow_table_head);
  free_StateTable(&datasets[dataset_fd]->asdm.state_table_head);
  free_StationTable(&datasets[dataset_fd]->asdm.station_table_head);
  free_SubscanTable(&datasets[dataset_fd]->asdm.subscan_table_head);
  free_SwitchCycleTable(&datasets[dataset_fd]->asdm.switchcycle_table_head);
  datasets[dataset_fd]->asdm.syscal_last_written = NULL;
  free_SysCal(&datasets[dataset_fd]->asdm.syscal_table_head);
  free_SysPower(&datasets[dataset_fd]->asdm.syspower_table_head);
  free_WeatherTable(&datasets[dataset_fd]->asdm.weather_table_head);
  FREE(datasets[dataset_fd]);

  while ((num_datasets > 0) && (datasets[num_datasets - 1] == NULL)) {
    num_datasets -= 1;
    if (num_datasets > 0) {
      REALLOC(datasets, num_datasets);
    } else {
      FREE(datasets);
    }
  }
}
