;;;; Networking: HTTP/1.1, fetching (redirects, cookies, data: URLs, the
;;;; decoding of documents) and the profile kept between runs.  The entry of
;;;; src/net/, which re-exports the names the other parts use.

(defpackage :clairn/net
  (:use)
  (:import-from :clairn/net/http
                #:response #:make-response #:response-status #:response-reason #:response-headers
                #:response-body #:response-url #:response-type #:response-header #:response-headers-all
                #:http-error #:serialize-request #:parse-response #:http-request
                #:*user-agent* #:*accept-language* #:*body-receiver*)
  (:import-from :clairn/net/profile
                #:*profile-directory* #:profile-directory #:directory-name
                #:register-profile-part #:profile-changed #:save-profile
                #:write-records #:read-records)
  (:import-from :clairn/net/fetch
                #:fetch #:fetch-text #:decode-document
                #:prescan-meta-charset #:content-type-charset #:content-type-mime
                #:*cookie-jar* #:clear-cookies
                #:response-encoding #:cookie-header-for #:store-cookie
                #:*fetch-hook* #:data-url-response #:request-referrer #:request-headers
                #:cross-site-p #:frame-site-for-cookies #:same-site-p #:registrable-domain
                #:*http-transport* #:clear-preflight-cache
                #:register-blob-url #:revoke-blob-url #:blob-url-entry #:blob-url-response
                #:cors-check)
  (:export #:response #:make-response #:response-status #:response-reason #:response-headers
           #:response-body #:response-url #:response-type #:response-header
           #:response-headers-all
           #:http-error #:serialize-request #:parse-response
           #:http-request #:fetch #:fetch-text #:decode-document
           #:prescan-meta-charset #:content-type-charset #:content-type-mime
           #:*user-agent* #:*accept-language* #:*body-receiver* #:*cookie-jar* #:clear-cookies
           #:response-encoding #:cookie-header-for #:store-cookie
           #:*fetch-hook* #:data-url-response #:request-referrer #:request-headers
           #:cross-site-p #:frame-site-for-cookies #:same-site-p #:registrable-domain
           #:*http-transport* #:clear-preflight-cache
           #:register-blob-url #:revoke-blob-url #:blob-url-entry #:blob-url-response
           #:cors-check
           #:*profile-directory* #:profile-directory #:directory-name
           #:register-profile-part #:profile-changed #:save-profile
           #:write-records #:read-records))
