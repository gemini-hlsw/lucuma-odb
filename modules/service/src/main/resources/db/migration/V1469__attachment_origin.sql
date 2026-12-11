-- The stored file a copied attachment was copied from.  NULL means the file is
-- its own origin.
ALTER TABLE t_attachment
  ADD COLUMN c_origin text NULL CHECK (c_origin IS NULL OR length(c_origin) > 0);
