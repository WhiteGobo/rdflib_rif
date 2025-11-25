from .validate_rifxml import validate_str
from lxml import etree

class InvalidRif(Exception):
    pass

