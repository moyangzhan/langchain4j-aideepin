# Sign-up, Login & Settings

> [← User Guide](../index.md) · [简体中文](../../../cn/guide/account/account.md)

## Sign Up

1. Click **Login** at the bottom-left and switch to the **Register** tab;
2. Fill in:

| Field | Requirement |
|---|---|
| Email | Login account and activation-mail recipient |
| Password | 6–24 characters |
| Confirm password | Must match ("Passwords don't match" otherwise) |
| Captcha | 4 characters; click the image to refresh |

3. Click **Register** — an activation email is sent.

> [!NOTE]
> If the mail doesn't arrive, check spam first; otherwise ask the admin to **activate you from the console** (see [Admin Console](../admin/admin.md#user-management)).

## Activation

1. Open the email and click the activation link — you land on the confirmation page;
2. Click the **Activate** button to finish: the page shows **success** with a 5-second countdown back to the home page, or the failure reason (most often an expired link);
3. If activation is stuck, the admin can activate you from the console.

## Login & Logout

- Log in with email and password (a captcha appears when needed);
- **Settings → Overview → Log out** signs you out.

## Forgot Password

Reset via the email link (valid for 8 hours): the system generates a random new password and includes it in the email body.

1. Click the link in the email — you land on the reset confirmation page;
2. The reset only applies after you click **Confirm reset**: the page shows **success** with a 5-second countdown back to the home page, or the failure reason (most often an expired link);
3. Then log in with the new password from the email and [change the password](#change-password) in Settings as soon as possible.

> [!WARNING]
> Opening the link just opens the confirmation page and never changes the password by itself; once confirmed, however, the emailed password stays valid indefinitely, so don't keep using it long-term.

## Change Password

1. Open **Settings → Change password**;
2. Enter the password, the new one, and repeat it;
3. Save.

## Preferences

Under **Settings → Overview**:

| Setting | Options |
|---|---|
| Theme | Auto / Light / Dark |
| Language | 简体中文 / English |

The tab also shows your avatar and name (auto-generated, read-only). Quota data: [Quota & Usage](usage.md).

---

Previous: [Model Selection](../model/model.md) · Next: [Quota & Usage](usage.md)
