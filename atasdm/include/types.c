/*!
 * \file types.c
 * \brief Routines to deal with some of our types
 * \author Jamie Stevens
 * \version 0.1
 * \copyright GPLv3
 * \date 2023-Mar-9 Initial revision
 */

#include <string.h>
#include "include/types.h"

/*!
 * \brief Copy an EntityRef
 * \param dest the destination EntityRef
 * \param src the source EntityRef
 */
void entityref_copy(EntityRef *dest, EntityRef *src) {
  // Just a few string copies.
  strncpy(dest->entity_uid, src->entity_uid, ENTITYREF_ID_STRING_LENGTH);
  strncpy(dest->part_id, src->part_id, ENTITYREF_ID_STRING_LENGTH);
  strncpy(dest->entity_type, src->entity_type, TAG_LENGTH);
}
