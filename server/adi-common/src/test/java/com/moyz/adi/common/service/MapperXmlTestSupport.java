package com.moyz.adi.common.service;

import org.w3c.dom.Document;
import org.xml.sax.SAXException;

import javax.xml.XMLConstants;
import javax.xml.parsers.DocumentBuilderFactory;
import javax.xml.parsers.ParserConfigurationException;
import java.io.IOException;
import java.io.InputStream;

/**
 * Test helper for parsing mapper XML with external DTD loading switched off.
 */
public final class MapperXmlTestSupport {

    private MapperXmlTestSupport() {
    }

    /**
     * Parses a mapper XML with external DTD loading off: the declared DTD address needs the network,
     * and parsing hangs when it is unreachable or slow.
     */
    public static Document parse(InputStream in) throws ParserConfigurationException, SAXException, IOException {
        DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
        factory.setFeature("http://apache.org/xml/features/nonvalidating/load-external-dtd", false);
        factory.setAttribute(XMLConstants.ACCESS_EXTERNAL_DTD, "");
        return factory.newDocumentBuilder().parse(in);
    }
}
