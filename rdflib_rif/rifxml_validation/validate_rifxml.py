#!/usr/bin/env python
import lxml
from lxml import etree
from lxml.etree import DocumentInvalid

import importlib.resources
from . import schema
_rif_schema_file = importlib.resources.files(schema).joinpath("PRD.xsd")


def main(xml_filepath):
    with open(_rif_schema_file, "r") as f:
        schema_doc = etree.parse(f)
    rif_schema: lxml.etree.XMLSchema = etree.XMLSchema(schema_doc)

    with open(xml_filepath, "r") as f:
        doc = etree.parse(f)
    print(rif_schema.validate(doc))
    rif_schema.assertValid(doc)

def validate_str(xml_str: str):
    """Validates given str as valid rif-format. Raises Exception on failure
    :raises: InvalidRif
    """
    with open(_rif_schema_file, "r") as f:
        schema_doc = etree.parse(f)
    rif_schema: lxml.etree.XMLSchema = etree.XMLSchema(schema_doc)

    doc = etree.fromstring(xml_str)
    rif_schema.assertValid(doc)
    return True

if __name__ == "__main__":
    raise Exception()
    xml_filepath = parse_input()
    main(xml_filepath)
