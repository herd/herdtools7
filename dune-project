(lang dune 3.12)
(name herdtools7)
(using menhir 2.0)
(cram enable)

(using dune_site 0.1)

(package
 (name herdtools7)
 (sites (share libdir)))

(package
 (name herdtools7-asl-pseudocode)
 (allow_empty))
