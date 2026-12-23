# Repository structure

The main kinds of files in the repository:

1. Release files
2. Imports
3. [Components](#components)

## Release files

Release file are the file that are considered part of the official ontology release and to be used by the community. A detailed description of the release artefacts can be found [here](https://github.com/INCATools/ontology-development-kit/blob/master/docs/ReleaseArtefacts.md).

## Imports

Imports are subsets of external ontologies that contain terms and axioms you would like to reuse in your ontology. These are considered "external", like dependencies in software development, and are not included in your "base" product, which is the [release artefact](https://github.com/INCATools/ontology-development-kit/blob/master/docs/ReleaseArtefacts.md) which contains only those axioms that you personally maintain.

These are the current imports in OHD

| Import | URL | Type |
| ------ | --- | ---- |
| bfo2_classes | http://purl.obolibrary.org/obo/bfo2_classes.owl | custom |
| caro | http://purl.obolibrary.org/obo/caro.owl | custom |
| cdt | http://purl.obolibrary.org/obo/cdt.owl | custom |
| ecto | http://purl.obolibrary.org/obo/ecto.owl | filter |
| fma-jaws-teeth | http://purl.obolibrary.org/obo/fma-jaws-teeth.owl | custom |
| fma-lymph | http://purl.obolibrary.org/obo/fma-lymph.owl | custom |
| fma-mouth-mucosa | http://purl.obolibrary.org/obo/fma-mouth-mucosa.owl | custom |
| fma-tmj | http://purl.obolibrary.org/obo/fma-tmj.owl | custom |
| fma-tongue | http://purl.obolibrary.org/obo/fma-tongue.owl | custom |
| iao | http://purl.obolibrary.org/obo/iao.owl | filter |
| ncbi | http://purl.obolibrary.org/obo/ncbi.owl | custom |
| obi | http://purl.obolibrary.org/obo/obi.owl | filter |
| ogms | http://purl.obolibrary.org/obo/ogms.owl | filter |
| omrse | http://purl.obolibrary.org/obo/omrse.owl | filter |
| ro | http://purl.obolibrary.org/obo/ro.owl | filter |
| omo | http://purl.obolibrary.org/obo/omo.owl | filter |
| go | http://purl.obolibrary.org/obo/go.owl | filter |
| ido | http://purl.obolibrary.org/obo/ido.owl | filter |
| envo | http://purl.obolibrary.org/obo/envo.owl | filter |
| chebi | http://purl.obolibrary.org/obo/chebi.owl | filter |
| emro | http://purl.obolibrary.org/obo/emro.owl | filter |
| pain | http://purl.obolibrary.org/obo/pain.owl | filter |
## Components

Components, in contrast to imports, are considered full members of the ontology. This means that any axiom in a component is also included in the ontology base - which means it is considered _native_ to the ontology. While this sounds complicated, consider this: conceptually, no component should be part of more than one ontology. If that seems to be the case, we are most likely talking about an import. Components are often not needed for ontologies, but there are some use cases:

1. There is an automated process that generates and re-generates a part of the ontology
2. A part of the ontology is managed in ROBOT templates
3. The expressivity of the component is higher than the format of the edit file. For example, people still choose to manage their ontology in OBO format (they should not) missing out on a lot of owl features. They may choose to manage logic that is beyond OBO in a specific OWL component.

These are the components in OHD

| Filename | URL |
| -------- | --- |
| dental_material.owl | None |
| ohd_contributors.owl | None |
