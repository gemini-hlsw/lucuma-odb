# Lucuma Security Overview

The design goal is distributed trust/verification via token-passing, which lets us service most requests on behalf of users without having to consult a central authority.

## JWTs

SSO issues JSON Web Tokens (JWTs), which are cryptographically signed tokens that contain (among other things) an expiration date and user identity.

API servers require that requests include a valid JWT in an `Authorization: Bearer` header. If the JWT is malformed, expired, or fails signature verification the request is rejected; otherwise the request is serviced under the encoded identity.

Lucuma JWTs expire after ten minutes and must be renewed (see **JWT Refresh** below).

#### Discussion

The Lucuma JWT is visible to Javascript code and is in principle vulnerable to theft via scripting attack. The short lifetime mitigates this threat somewhat.

## JWT Refresh

SSO issues a non-expiring HTTP-Only cookie representing the user's persistent session. This cookie allows retrieval of a (new) JWT from SSO at any time. By this mechanism web applications can resume user sessions on load, and can replace JWTs before they expire.

When a user logs out, the session is deleted from SSO and the (now invalid) cookie is forgotten.

#### Discussion

HTTP Only cookies are not accessible from Javascript and are only sent with secure requests, so they can only be stolen by a thief who has physical access to a user's machine.

The cookie holds a random session token. SSO stores only the SHA-384 hash of the token, so a copy of the SSO database does not contain working tokens.

## API Keys

Advanced users can request an API key, which functions much like a JWT but does not expire and must be revoked explicitly. It is otherwise equivalent from the user's point of view and is passed in the same `Authorization: Bearer` header.

API servers validate API keys with SSO, receiving user identities in response (as a JWT that is valid for 3h). `SsoClient` caches each result for at most 5 minutes.

Users can revoke API keys at any time. An API server may keep using a revoked key for the 5-minute cache life, plus the life of any cache of its own (the ODB GraphQL routes cache authentication results for 30 minutes).

#### Discussion

An API key has the format `gpp_<id>_<secret>`, where `<id>` is the key identifier in lowercase hex and `<secret>` is 64 random hex characters. SSO maintains a table of API key identifiers and SHA-256 hashes of the secrets. The full API key is unrecoverable.

Keys in the old `<id>.<secret>` format were revoked. SSO, and API servers that use a `lucuma-sso-backend-client` version that knows the new format, refuse them with a message that tells the user to create a new key. An API server on an older client version does not recognize new keys, and it can accept a cached old key until the key's JWT expires (at most 3 hours after the revocation).

Users accept responsibility for protecting API keys.

## Service Accounts

Services which need to communicate directly (outside forwarded requests on behalf of a user) use service accounts that are created via a one-off program that is unavailable through any web API and must be invoked via `heroku run -a <sso-app> create-service-user <service-name>`. This program responds with a non-expiring JWT that can be provided to the API service on startup.

#### Discussion

Service JWTs are all-powerful, and like the SSO private key they exist only in service configuration.

## SSO Signing Keys

All API services are given the SSO private key as part of their configuration. If this key changes they all need to be reconfigured and restarted.

#### Discussion

The SSO private key is known only to SSO, and exists only as part of the service configuration on Heroku. Theft would require access to the organization's Heroku account.

A DNS attack could allow someone to spoof SSO, but without the private key no API server would accept JWTs it issued. This is why API servers do not ask SSO for its key on startup, and instead have it hardcoded into their configuration.

## ORCID Authentication

SSO delegates authentication to ORCID via an OAuth2 token exchange. User profile information is updated in the SSO cache on login and will propagate to use JWTs and API key sessions as they expire.

#### Discussion

- After login the browser is redirected to the caller-supplied `state` value. To keep the login flow from being used as an open redirect, SSO accepts only an absolute `https` URI (`http` in the local environment) with no user information and a host on the cookie domain. Everything else, including relative URIs and scheme-only forms such as `http:attacker.example`, is rejected with `400 Bad Request` and logged. The check runs in both stages of the flow.

## Transport Security

- SSO, the ODB, the ITC and the resource service add `Strict-Transport-Security: max-age=86400; includeSubDomains` to every response in every environment except local, which serves plain HTTP. After one HTTPS visit the browser refuses plain HTTP for that host. The header covers only the host that sends it. Other hosts on the cookie domain, such as Explore, must send their own.
- Plain HTTP is refused in every environment except local. The Heroku router reports the original scheme in `X-Forwarded-Proto`. SSO answers a plain HTTP request with a `301` redirect to the same URL over HTTPS. The ODB answers `403 Forbidden`, because a redirect would hide that the client already sent its token in clear text. A request without the header did not come through the router and is served.
