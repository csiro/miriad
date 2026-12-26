/*!
 * \file processor.h
 * \brief Structure that describes a processor's characteristics
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-23 Initial revision
 */

#ifndef ASDMLIB_TABLE_PROCESSOR_H
#define ASDMLIB_TABLE_PROCESSOR_H

#include "include/types.h"

/*!
 * \brief Our type definition for the ProcessorTable structure
 */
typedef struct processor_table_s ProcessorTable;

/*!
 * \brief Structure for the (A)SDM Processor table
 */
struct processor_table_s {
  /*!
   * \brief The ID tag for this processor entry
   */
  ProcessorTag processorId;
  /*!
   * \brief The associated tag, from either a correlator, or square
   *        law detector, or radiometer, depending on the value of
   *        processorSubType
   */
  Tag modeId;
  /*!
   * \brief The generic type of the processor
   */
  ProcessorType processorType;
  /*!
   * \brief The type of processor referred to by modeId
   */
  ProcessorSubType processorSubType;
  /*!
   * \brief This is a linked list
   */
  ProcessorTable *next;
};

// Routines we have to deal with this table, in processor.c.
ProcessorTable *new_ProcessorTable_row(ProcessorTable **head,
                                       ProcessorType processor_type,
                                       ProcessorSubType processor_sub_type,
                                       Tag mode_id);
ProcessorTable *find_ProcessorTable_row(ProcessorTable **head, ProcessorTag id);
void free_ProcessorTable_row(ProcessorTable *row);
void free_ProcessorTable(ProcessorTable **head);
#endif
