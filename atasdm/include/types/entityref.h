/*!
 * \file entityref.h
 * \brief A definition for the EntityRef type
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-14 Initial revision
 */

#ifndef ASDMLIB_TYPES_ENTITYREF_H
#define ASDMLIB_TYPES_ENTITYREF_H

#include "include/types/tag.h"

/*!
 * \brief The maximum length of a UID element string
 */
#define ASDMLIB_UID_ELEMENT_LENGTH 20

/*!
 * \brief The length of a ID string in the EntityRef
 */
#define ENTITYREF_ID_STRING_LENGTH (6 * ASDMLIB_UID_ELEMENT_LENGTH)

/*!
 * \brief The EntityRef type is a structure
 */
typedef struct {
  /*!
   * \brief Each reference has to have a UID
   */
  char entity_uid[ENTITYREF_ID_STRING_LENGTH];
  /*!
   * \brief And a part ID
   */
  char part_id[ENTITYREF_ID_STRING_LENGTH];
  /*!
   * \brief The type of entity we're referencing
   */
  char entity_type[TAG_LENGTH];
} EntityRef;

#endif
