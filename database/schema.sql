-- Raw source tables are created by import_genome.py without type inference.
PRAGMA user_version=1;
CREATE TABLE cohort(donor TEXT PRIMARY KEY REFERENCES donors(icgc_donor_id));
CREATE UNIQUE INDEX donor_id ON donors(icgc_donor_id);
CREATE UNIQUE INDEX sample_id ON samples(icgc_sample_id);
CREATE UNIQUE INDEX specimen_id ON specimens(icgc_specimen_id);
INSERT INTO cohort VALUES ('DO32887'),('DO33200'),('DO49184');
CREATE INDEX gene_id ON genes(ensembl_gene_id,hgnc_symbol);
CREATE INDEX clinical_locus ON clinvar(assembly,gene_symbol,chromosome,start,stop);
CREATE TABLE chromosomes(chr TEXT PRIMARY KEY, rank INTEGER UNIQUE);
WITH RECURSIVE nums(n) AS (VALUES(1) UNION ALL SELECT n+1 FROM nums WHERE n<22)
INSERT INTO chromosomes SELECT CAST(n AS TEXT), n FROM nums;
INSERT INTO chromosomes VALUES ('X',23),('Y',24);

CREATE TABLE annotations(
  annotation_id INTEGER PRIMARY KEY,
  donor TEXT NOT NULL REFERENCES cohort(donor), id TEXT NOT NULL,
  chr TEXT NOT NULL REFERENCES chromosomes(chr), pos INTEGER NOT NULL, "end" INTEGER NOT NULL,
  ref TEXT NOT NULL, alt TEXT NOT NULL, sample_id TEXT NOT NULL REFERENCES samples(icgc_sample_id),
  strategy TEXT NOT NULL, depth INTEGER NOT NULL, reads INTEGER NOT NULL,
  vaf REAL GENERATED ALWAYS AS (1.0*reads/NULLIF(depth,0)) VIRTUAL,
  protein TEXT, cds TEXT, verification TEXT, type TEXT, effect TEXT,
  gene TEXT, transcript TEXT, symbol TEXT NOT NULL,
  hit INTEGER NOT NULL DEFAULT 0 CHECK(hit IN (0,1)),
  CHECK(depth>0 AND reads BETWEEN 0 AND depth)
);
WITH names AS (
  SELECT ensembl_gene_id,group_concat(hgnc_symbol,' / ') AS symbol
  FROM (SELECT DISTINCT ensembl_gene_id,hgnc_symbol FROM genes
        WHERE hgnc_symbol<>'' ORDER BY rowid)
  GROUP BY ensembl_gene_id
)
INSERT INTO annotations(donor,id,chr,pos,"end",ref,alt,sample_id,strategy,depth,reads,
                        protein,cds,verification,type,effect,gene,transcript,symbol)
SELECT m.icgc_donor_id,m.icgc_mutation_id,m.chromosome,m.chromosome_start,m.chromosome_end,
       m.mutated_from_allele,m.mutated_to_allele,m.icgc_sample_id,m.sequencing_strategy,
       m.total_read_count,m.mutant_allele_read_count,m.aa_mutation,m.cds_mutation,
       m.verification_status,m.mutation_type,m.consequence_type,m.gene_affected,m.transcript_affected,
       coalesce(n.symbol,nullif(m.gene_affected,''),'—')
FROM mutations AS m JOIN cohort c ON c.donor=m.icgc_donor_id
JOIN chromosomes k ON k.chr=m.chromosome
LEFT JOIN names n ON n.ensembl_gene_id=m.gene_affected
WHERE m.assembly_version='GRCh37'
ORDER BY k.rank, CAST(m.chromosome_start AS INTEGER),m.icgc_donor_id,m.rowid;
CREATE INDEX variant_identity ON annotations(donor,id,gene);
CREATE INDEX mutation_id ON annotations(id);
CREATE INDEX variant_symbol ON annotations(symbol COLLATE NOCASE);
CREATE INDEX variant_range ON annotations(chr,pos,"end");
CREATE INDEX variant_sample ON annotations(sample_id,effect);
CREATE INDEX variant_strategy ON annotations(strategy,donor);
CREATE TABLE clinical AS
SELECT DISTINCT a.donor,a.id,a.gene,g.hgnc_symbol,a.chr,a.pos,a.ref,a.alt,
       c.clinical_significance,c.review_status,CAST(c.variant_id AS INTEGER) variant_id
FROM annotations a
JOIN genes g ON a.gene=g.ensembl_gene_id AND g.hgnc_symbol<>''
JOIN clinvar c ON c.assembly='GRCh37' AND g.hgnc_symbol=c.gene_symbol
 AND a.chr=trim(c.chromosome,'''') AND a.pos=CAST(c.start AS INTEGER)
 AND a."end"=CAST(c.stop AS INTEGER) AND a.ref=c.reference_allele AND a.alt=c.alternate_allele
ORDER BY a.annotation_id;
CREATE INDEX matched_id ON clinical(donor,id,gene);
UPDATE annotations AS a SET hit=1 WHERE EXISTS (
 SELECT 1 FROM clinical c WHERE c.donor=a.donor AND c.id=a.id AND c.gene=a.gene);
CREATE INDEX variant_match ON annotations(hit) WHERE hit=1;

CREATE TABLE segments AS
SELECT m.icgc_donor_id donor,m.chromosome chr,CAST(m.chromosome_start AS INTEGER) start,
       CAST(m.chromosome_end AS INTEGER) "end",CAST(m.copy_number AS REAL) copies
FROM copy_number m JOIN cohort c ON c.donor=m.icgc_donor_id
JOIN chromosomes k ON k.chr=m.chromosome
WHERE m.icgc_specimen_id IN (SELECT icgc_specimen_id FROM mutations WHERE assembly_version='GRCh37'
 AND chromosome IN (SELECT chr FROM chromosomes) AND icgc_donor_id IN (SELECT donor FROM cohort))
ORDER BY m.rowid;
CREATE INDEX segment_range ON segments(donor,chr,start,"end");
CREATE TABLE links AS
SELECT m.icgc_donor_id donor,m.chr_from a,m.chr_to b,CAST(m.chr_from_bkpt AS INTEGER) x,
       CAST(m.chr_to_bkpt AS INTEGER) y,m.annotation label
FROM structural m JOIN cohort c ON c.donor=m.icgc_donor_id
JOIN chromosomes f ON f.chr=m.chr_from JOIN chromosomes t ON t.chr=m.chr_to
WHERE m.chr_from<>m.chr_to OR abs(m.chr_from_bkpt-m.chr_to_bkpt)>1000000
ORDER BY m.rowid;
CREATE INDEX link_donor ON links(donor,label);
CREATE VIEW scenario_counts AS
WITH choices(mode,method) AS (VALUES('full','all'),('base','all'),('full','WGS'),('base','WGS'))
SELECT mode,method,donor,count(*) AS records,count(DISTINCT id) AS events,
       count(DISTINCT sample_id||':'||id) AS observations
FROM choices JOIN annotations ON (mode='full' OR effect<>'intron_variant')
 AND (method='all' OR strategy='WGS') GROUP BY mode,method,donor;
ANALYZE;
