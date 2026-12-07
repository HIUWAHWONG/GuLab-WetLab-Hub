# Copy this file to <data folder>/system/site_config.R on the lab PC and fill in your lab's values.
# It stays on that PC only - the code on GitHub never contains institution-specific names, hosts, paths or phone numbers.
# Any key you leave out falls back to a neutral default (the matching feature simply stays empty or switched off).
list(
  account_label = "account name",          # how people sign in, e.g. "COH account name" or "university login"
  inst_short = "Institution",              # short institution name on labels, e.g. "COH"
  inst_name = "your institution",          # full name in sentences, e.g. "City of Hope"
  erp_host = "erp.example.org",            # host name of the ERP / purchasing website (ERP sync only talks to this host)
  erp_site = "ERPSITE",                    # ERP environment id used in its URLs
  nas_unc = "\\\\nas\\share",              # network share that holds protocols and requisition folders
  ship_to = "Jane Doe",                    # default "Ship to" contact on requisitions
  default_operator = "jdoe",               # default order operator (user id)
  seed_author = "admin",                   # author shown on the protocols that ship with the first install
  known_users = data.frame(id = c("jdoe"), label = c("Jane Doe (jdoe)"), stringsAsFactors = FALSE),
  site_building = "", site_department = "", site_pi = "",
  alarm_contacts_blank = list(list(name = "Contact 1", phone = "", email = "")),
  alarm_reference_title = "Alarm quick reference",
  alarm_reference_lines = c("Add your facility's alarm-handling notes here, one line per bullet."),
  ln2_ident_seeds = list()                 # optional: identity cards of your liquid nitrogen tanks, keyed LN2-TANK-1, LN2-TANK-2
)
