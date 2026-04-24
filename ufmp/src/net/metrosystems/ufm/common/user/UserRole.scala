package net.metrosystems.ufm.common.user

object UserRole extends Enumeration {
	/* For development */	
	val FULLACCESS = 1 /*"READWRITE"*/
	val NOACCESS  = 0 /*"NOACCESS"*/
  	
	/* All these variables are stored in table C20_FUNCTIONS column NAME */
	/* val DC = "DC" Removed  User role distribution center */
	/* val CB = "CB" Removed User role central buyer */
	/*val CM = "CM"  Remved User role category manager */
	val ADMIN = 4 /*"ADMIN" User role ADMIN - 4*/
	val STORE = 6 /*"BKZ" User role STORE */
	val READ = 3 /*"READ" User role READONLY - 3*/
	val SC = 7 /*"SC" User role SUPPLYCHAIN  - 7*/
	val CM = 8 /*"CMCB" User role CMCB */
	val STORE2 = 9 /*"BKZ2" User role STORE2 */
		
		
  /* modified ones
3	READ
4	ADMIN
6	STORE ORDER
7	SC
8	CATEGORY MANAGER
9	STORE ORDER + STORE DSD
   */
}
