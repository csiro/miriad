#include <stdlib.h>
#include "include/memory.h"
#include "include/tree.h"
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

void asdmlib_tree_node_free(asdmlib_tree_node *node) {
  FREE(node->children);
  FREE(node->children_keys);
  FREE(node->children_values);
  FREE(node);
}

void asdmlib_tree_free(asdmlib_tree_node *node) {
  if (node == NULL) {
    return;
  }
  int i;
  for (i = 0; i < node->num_children; i++) {
    asdmlib_tree_free(node->children[i]);
  }
  asdmlib_tree_node_free(node);
}

void free_AntennaTable_row(AntennaTable *row) {
  // We don't need to do anything since no memory was allocated.
  return;
}

void free_AntennaTable(AntennaTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  AntennaTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_AntennaTable_row(q);
    FREE(q);
  }
}

void free_ConfigDescriptionTable_row(ConfigDescriptionTable *row) {
  FREE(row->atmPhaseCorrection);
  FREE(row->antennaId);
  FREE(row->feedId);
  FREE(row->switchCycleId);
  FREE(row->dataDescriptionId);
  FREE(row->dataDescriptionType);
  
  return;
}

void free_ConfigDescriptionTable(ConfigDescriptionTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  ConfigDescriptionTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_ConfigDescriptionTable_row(q);
    FREE(q);
  }
}

void free_CorrelatorModeTable_row(CorrelatorModeTable *row) {
  FREE(row->basebandNames);
  FREE(row->basebandConfig);
  FREE(row->axesOrderArray);
  FREE(row->filterMode);
  return;
}

void free_CorrelatorModeTable(CorrelatorModeTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  CorrelatorModeTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_CorrelatorModeTable_row(q);
    FREE(q);
  }

}

void free_DataDescriptionTable_row(DataDescriptionTable *row) {
  // No memory allocation was made.
  return;
}

void free_DataDescriptionTable(DataDescriptionTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  DataDescriptionTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_DataDescriptionTable_row(q);
    FREE(q);
  }
}

void free_ExecBlockTable_row(ExecBlockTable *row) {
  int i;
  // Free the strings that we allocated.
  if (row->observingLog != NULL) {
    for (i = 0; i < row->numObservingLog; i++) {
      FREE(row->observingLog[i]);
    }
  }
  FREE(row->observingLog);

  FREE(row->antennaId);

  return;
}

void free_ExecBlockTable(ExecBlockTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  ExecBlockTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_ExecBlockTable_row(q);
    FREE(q);
  }
}

void free_FeedTable_row(FeedTable *row) {
  int i, j;
  for (i = 0; i < row->numAntennas; i++) {
    for (j = 0; j < row->numReceptor; j++) {
      if (row->beamOffset != NULL && row->beamOffset[i] != NULL) FREE(row->beamOffset[i][j]);
      if (row->focusReference != NULL && row->focusReference[i] != NULL) FREE(row->focusReference[i][j]);
      if (row->polResponse != NULL && row->polResponse[i] != NULL) FREE(row->polResponse[i][j]);
    }
    if (row->beamOffset != NULL) FREE(row->beamOffset[i]);
    if (row->focusReference != NULL) FREE(row->focusReference[i]);
    if (row->polResponse != NULL) FREE(row->polResponse[i]);
  }
  FREE(row->beamOffset);
  FREE(row->focusReference);
  FREE(row->polResponse);
  
  FREE(row->antennaId);
  FREE(row->receiverId);
  FREE(row->receptorAngle);
  FREE(row->polarizationTypes);
}

void free_FeedTable(FeedTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  FeedTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_FeedTable_row(q);
    FREE(q);
  }
}

void free_FieldTable_row(FieldTable *row) {
  int i;
  for (i = 0; i < row->numPoly; i++) {
    if (row->delayDir != NULL) FREE(row->delayDir[i]);
    if (row->phaseDir != NULL) FREE(row->phaseDir[i]);
    if (row->referenceDir != NULL) FREE(row->referenceDir[i]);
  }
  FREE(row->delayDir);
  FREE(row->phaseDir);
  FREE(row->referenceDir);

  return;
}

void free_FieldTable(FieldTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  FieldTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_FieldTable_row(q);
    FREE(q);
  }
}

void free_FlagTable_row(FlagTable *row) {
  int i;
  if (row->channel != NULL) {
    for (i = 0; i < row->numChan; i++) {
      FREE(row->channel[i]);
    }
  }
  FREE(row->antennaId);
  FREE(row->polarizationType);
  FREE(row->spectralWindowId);
  FREE(row->pairedAntennaId);
  FREE(row->channel);

  return;
}

void free_FlagTable(FlagTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  FlagTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_FlagTable_row(q);
    FREE(q);
  }
}

void free_MainTable_row(MainTable *row) {
  if (row == NULL) {
    return;
  }
  FREE(row->stateId);
}

void free_MainTable(MainTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  MainTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_MainTable_row(q);
    FREE(q);
  }
}

void free_PolarizationTable_row(PolarizationTable *row) {
  int i;
  if (row->corrProduct != NULL) {
    for (i = 0; i < row->numCorr; i++) {
      FREE(row->corrProduct[i]);
    }
  }
  FREE(row->corrType);
  FREE(row->corrProduct);

  return;
}

void free_PolarizationTable(PolarizationTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  PolarizationTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_PolarizationTable_row(q);
    FREE(q);
  }
}

void free_ProcessorTable_row(ProcessorTable *row) {
  // No memory allocation was made.
  return;
}

void free_ProcessorTable(ProcessorTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  ProcessorTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_ProcessorTable_row(q);
    FREE(q);
  }
}

void free_ReceiverTable_row(ReceiverTable *row) {
  FREE(row->spectralWindowId);
  FREE(row->freqLO);
  FREE(row->sidebandLO);

  return;
}

void free_ReceiverTable(ReceiverTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  ReceiverTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_ReceiverTable_row(q);
    FREE(q);
  }
}

void free_SBSummaryTable_row(SBSummaryTable *row) {

  int i;
  // Free the strings that we allocated.
  if (row->observingMode != NULL) {
    for (i = 0; i < row->numObservingMode; i++) {
      FREE(row->observingMode[i]);
    }
  }
  FREE(row->observingMode);

  if (row->scienceGoal != NULL) {
    for (i = 0; i < row->numScienceGoal; i++) {
      FREE(row->scienceGoal[i]);
    }
  }
  FREE(row->scienceGoal);

  if (row->weatherConstraint != NULL) {
    for (i = 0; i < row->numWeatherConstraint; i++) {
      FREE(row->weatherConstraint[i]);
    }
  }
  FREE(row->weatherConstraint);

  return;
  
}

void free_SBSummaryTable(SBSummaryTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  SBSummaryTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_SBSummaryTable_row(q);
    FREE(q);
  }
}

void free_ScanTable_row(ScanTable *row) {
  int i;
  if (row->fieldName != NULL) {
    for (i = 0; i < row->numField; i++) {
      FREE(row->fieldName[i]);
    }
  }
  FREE(row->scanIntent);
  FREE(row->calDataType);
  FREE(row->calibrationOnLine);
  FREE(row->calibrationFunction);
  FREE(row->calibrationSet);
  FREE(row->calPattern);
  FREE(row->fieldName);
  
  // This memory should have been freed when the scan was closed, but we
  // try again here if the number of config descriptions hasn't been reset to 0.
  for (i = 0; i < row->num_configdescriptions; i++) {
    FREE(row->summary_configdescriptions[i].spectralWindowId);
    FREE(row->summary_configdescriptions[i].spectralWindowIndex);
    FREE(row->summary_configdescriptions[i].axes_order);
    FREE(row->summary_configdescriptions[i].cross_binary_data_positions.axis_length);
    FREE(row->summary_configdescriptions[i].cross_binary_data_positions.axis_minimum);
    FREE(row->summary_configdescriptions[i]
             .cross_binary_data_positions.binary_positions);
    row->summary_configdescriptions[i].cross_binary_data_positions.num_axes = 0;
    FREE(row->summary_configdescriptions[i].auto_binary_data_positions.axis_length);
    FREE(row->summary_configdescriptions[i].auto_binary_data_positions.axis_minimum);
    FREE(row->summary_configdescriptions[i]
             .auto_binary_data_positions.binary_positions);
    row->summary_configdescriptions[i].auto_binary_data_positions.num_axes = 0;
    FREE(row->summary_configdescriptions[i].flags_binary_data_positions.axis_length);
    FREE(row->summary_configdescriptions[i].flags_binary_data_positions.axis_minimum);
    FREE(row->summary_configdescriptions[i].flags_binary_data_positions.binary_positions);
    row->summary_configdescriptions[i].flags_binary_data_positions.num_axes = 0;
    asdmlib_tree_free(row->summary_configdescriptions[i].axes_root_node);
    xmlFreeDoc(row->summary_configdescriptions[i].sdm_data_header_xml);
  }
  FREE(row->summary_configdescriptions);

  return;
}

void free_ScanTable(ScanTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  ScanTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_ScanTable_row(q);
    FREE(q);
  }
}

void free_SourceTable_row(SourceTable *row) {
  FREE(row->spectralWindowId);

  return;
}

void free_SourceTable(SourceTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  SourceTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_SourceTable_row(q);
    FREE(q);
  }
}

void free_SpectralWindowTable_row(SpectralWindowTable *row) {
  // Free our arrays (although they may never have been actually allocated.
  FREE(row->chanFreqArray);
  FREE(row->chanWidthArray);
  FREE(row->effectiveBwArray);
  FREE(row->lineArray);
  FREE(row->resolutionArray);
  FREE(row->assocNature);
  FREE(row->assocSpectralWindowId);

  return;
}

void free_SpectralWindowTable(SpectralWindowTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  SpectralWindowTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_SpectralWindowTable_row(q);
    FREE(q);
  }
}

void free_StateTable_row(StateTable *row) {
  // We don't need to do anything since no memory was allocated.
  return;
}

void free_StateTable(StateTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  StateTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_StateTable_row(q);
    FREE(q);
  }
}

void free_StationTable_row(StationTable *row) {
  // We don't need to do anything since no memory was allocated.
  return;
}

void free_StationTable(StationTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  StationTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_StationTable_row(q);
    FREE(q);
  }
}

void free_SubscanTable_row(SubscanTable *row) {
  // Free the memory that we allocated.
  int i;
  for (i = 0; i < row->num_configuration_descriptions; i++) {
    if (row->datafile_entity_id != NULL) FREE(row->datafile_entity_id[i]);
    if (row->cached_binary_components != NULL) FREE(row->cached_binary_components[i]);
  }
  FREE(row->datafile_entity_id);
  FREE(row->datafile);
  FREE(row->datafile_maintable_entry);
  FREE(row->datafile_binary_sizes);
  FREE(row->numSubintegration);
  FREE(row->cached_binary_components);
  return;
}

void free_SubscanTable(SubscanTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  SubscanTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_SubscanTable_row(q);
    FREE(q);
  }
}

void free_SwitchCycleTable_row(SwitchCycleTable *row) {
  int i;
  if (row->dirOffsetArray != NULL) {
    for (i = 0; i < row->numStep; i++) {
      FREE(row->dirOffsetArray[i]);
    }
  }
  FREE(row->dirOffsetArray);
  FREE(row->weightArray);
  FREE(row->freqOffsetArray);
  FREE(row->stepDurationArray);

  return;
}

void free_SwitchCycleTable(SwitchCycleTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  SwitchCycleTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_SwitchCycleTable_row(q);
    FREE(q);
  }
}

void free_SysCal_row(SysCal *row) {
  if (row == NULL) {
    return;
  }

  for (int i = 0; i < row->numReceptor; i++) {
    if (row->tcalSpectrum != NULL) {
      FREE(row->tcalSpectrum[i]);
    }
    if (row->trxSpectrum != NULL) {
      FREE(row->trxSpectrum[i]);
    }
    if (row->tskySpectrum != NULL) {
      FREE(row->tskySpectrum[i]);
    }
    if (row->tsysSpectrum != NULL) {
      FREE(row->tsysSpectrum[i]);
    }
    if (row->tantSpectrum != NULL) {
      FREE(row->tantSpectrum[i]);
    }
    if (row->tantTsysSpectrum != NULL) {
      FREE(row->tantTsysSpectrum[i]);
    }
    if (row->phaseDiffSpectrum != NULL) {
      FREE(row->phaseDiffSpectrum[i]);
    }
  }
  FREE(row->tcalSpectrum);
  FREE(row->trxSpectrum);
  FREE(row->tskySpectrum);
  FREE(row->tsysSpectrum);
  FREE(row->tantSpectrum);
  FREE(row->tantTsysSpectrum);
  FREE(row->phaseDiffSpectrum);
  row->tcalFlag = false;
  row->trxFlag = false;
  row->tskyFlag = false;
  row->tsysFlag = false;
  row->tantFlag = false;
  row->tantTsysFlag = false;
  row->phaseDiffFlag = false;
}

void free_SysCal(SysCal **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  SysCal *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_SysCal_row(q);
    FREE(q);
  }
}

void free_SysPower(SysPower **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  SysPower *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    FREE(q);
  }
}

void free_WeatherTable_row(WeatherTable *row) {
  // We don't need to do anything since no memory was allocated.
  return;
}

void free_WeatherTable(WeatherTable **head) {
  if ((head == NULL) || (*head == NULL)) {
    return;
  }

  WeatherTable *q = NULL;
  while (*head != NULL) {
    q = *head;
    *head = (*head)->next;
    free_WeatherTable_row(q);
    FREE(q);
  }
}
